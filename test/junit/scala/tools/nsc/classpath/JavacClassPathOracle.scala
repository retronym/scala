package scala.tools.nsc.classpath

import java.io.{ByteArrayOutputStream, File, OutputStream}
import java.net.URI
import java.nio.file.{Files, Path}
import java.util.Collections
import java.util.jar.{Attributes, JarEntry, JarOutputStream, Manifest}
import javax.lang.model.element.{ExecutableElement, TypeElement}
import javax.tools.{Diagnostic, DiagnosticListener, JavaFileObject, SimpleJavaFileObject, ToolProvider}

import com.sun.source.util.JavacTask

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.reflect.io.AbstractFile
import scala.tools.asm.{ClassReader, ClassVisitor, MethodVisitor, Opcodes}
import scala.tools.nsc.{CloseableRegistry, Settings}
import scala.tools.nsc.util.ClassPath
import scala.tools.util.PathResolver

/** What the compiler's class path and javac make of the same JARs and the same `-release`.
 *
 *  The compiler reads JARs itself, which is a second implementation of what javac does for a class path. A view is
 *  the classes found by name, with the methods each declares, so that two versions of a class in a multi-release JAR
 *  can be told apart.
 */
object JavacClassPathOracle {
  type View = Map[String, List[String]]

  /** Compiles Java sources, given as binary class name and code, for the oldest release javac still targets. */
  def javac(sources: (String, String)*): Map[String, Array[Byte]] = {
    val out = Files.createTempDirectory("oracle-classes")
    val units = sources.map { case (name, code) =>
      new SimpleJavaFileObject(URI.create("string:///" + name.replace('.', '/') + ".java"), JavaFileObject.Kind.SOURCE) {
        override def getCharContent(ignoreEncodingErrors: Boolean): CharSequence = code
      }
    }
    val ok = ToolProvider.getSystemJavaCompiler.getTask(null, null, null, List("-d", out.toString, "--release", "8", "-Xlint:-options", "-proc:none").asJava, null, units.asJava).call()
    assert(ok, s"javac failed for ${sources.map(_._1)}")
    val result = Map.newBuilder[String, Array[Byte]]
    Files.walk(out).forEach { p =>
      if (p.toString.endsWith(".class")) result += out.relativize(p).toString.replace('\\', '/') -> Files.readAllBytes(p)
    }
    result.result()
  }

  /** Writes a JAR. A file under `META-INF/versions` makes it a multi-release JAR. */
  def writeJar(jar: Path, files: Map[String, Array[Byte]], multiRelease: Boolean = true): Path = {
    val manifest = new Manifest()
    manifest.getMainAttributes.put(Attributes.Name.MANIFEST_VERSION, "1.0")
    if (multiRelease) manifest.getMainAttributes.put(new Attributes.Name("Multi-Release"), "true")
    val out = new JarOutputStream(Files.newOutputStream(jar), manifest)
    try files.toList.sortBy(_._1).foreach { case (name, bytes) =>
      out.putNextEntry(new JarEntry(name))
      out.write(bytes)
      out.closeEntry()
    } finally out.close()
    jar
  }

  private def methodsOf(bytes: Array[Byte]): List[String] = {
    val names = mutable.ListBuffer.empty[String]
    new ClassReader(bytes).accept(new ClassVisitor(Opcodes.ASM9) {
      override def visitMethod(access: Int, name: String, descriptor: String, signature: String, exceptions: Array[String]): MethodVisitor = {
        if (name != "<init>" && name != "<clinit>") names += name
        null
      }
    }, ClassReader.SKIP_CODE)
    names.toList.sorted
  }

  /** The compiler's view: each class as found by name, and as found by listing its package. They must agree. */
  def compilerView(classPath: Seq[Path], release: Option[String], classNames: Seq[String], configure: Settings => Unit = _ => ()): (View, View) = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.classpath.value = classPath.mkString(File.pathSeparator)
    release.foreach(settings.release.value = _)
    configure(settings)
    val registry = new CloseableRegistry
    try {
      val cp: ClassPath = new PathResolver(settings, registry).result
      def read(file: AbstractFile) = methodsOf(file.toByteArray)
      val byName = classNames.flatMap(n => cp.findClassFile(n).map(f => n -> read(f))).toMap
      val listed = classNames.flatMap { n =>
        val (pkg, simple) = PackageNameUtils.separatePkgAndClassNames(n)
        val inPackage = if (pkg.isEmpty || cp.hasPackage(PackageName(pkg))) cp.classes(PackageName(pkg)) else Nil
        inPackage.find(_.name == simple).flatMap(_.binary).map(f => n -> read(f))
      }.toMap
      (byName, listed)
    } finally registry.close()
  }

  /** javac's view for `--release` (or without it, for the running JDK). */
  def javacView(classPath: Seq[Path], release: Option[String], classNames: Seq[String]): View = {
    val nothing = new SimpleJavaFileObject(URI.create("string:///Nothing.java"), JavaFileObject.Kind.SOURCE) {
      override def getCharContent(ignoreEncodingErrors: Boolean): CharSequence = "class Nothing {}"
    }
    val errors = mutable.ListBuffer.empty[String]
    val listener = new DiagnosticListener[JavaFileObject] {
      def report(d: Diagnostic[_ <: JavaFileObject]): Unit = if (d.getKind == Diagnostic.Kind.ERROR) errors += d.getMessage(null)
    }
    val options = release.toList.flatMap(List("--release", _)) ::: List("-classpath", classPath.mkString(File.pathSeparator), "-Xlint:-options", "-proc:none")
    val task = ToolProvider.getSystemJavaCompiler.getTask(null, null, listener, options.asJava, null, Collections.singletonList(nothing)).asInstanceOf[JavacTask]
    task.analyze()
    assert(errors.isEmpty, errors.mkString("; "))
    val elements = task.getElements
    classNames.flatMap { n =>
      // javac names a member class by its canonical name. No class of these tests has a `$` of its own.
      Option(elements.getTypeElement(n.replace('$', '.'))).map { (t: TypeElement) =>
        n -> t.getEnclosedElements.asScala.collect { case m: ExecutableElement if !m.getSimpleName.contentEquals("<init>") => m.getSimpleName.toString }.toList.sorted
      }
    }.toMap
  }

  def bytes(write: OutputStream => Unit): Array[Byte] = { val b = new ByteArrayOutputStream; write(b); b.toByteArray }
}
