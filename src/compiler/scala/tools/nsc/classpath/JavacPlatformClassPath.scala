/*
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
 */

package scala.tools.nsc.classpath

import java.io.{ByteArrayInputStream, Closeable, File => JFile}
import java.net.{URI, URL}
import java.nio.file.{FileSystem, Files, Path => JPath}
import java.util.concurrent.ConcurrentHashMap
import javax.lang.model.element.{Element, ModuleElement, PackageElement, TypeElement}
import javax.lang.model.util.Elements
import javax.tools.{Diagnostic, DiagnosticListener, JavaFileManager, JavaFileObject, SimpleJavaFileObject, StandardJavaFileManager, ToolProvider}

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.reflect.io.{AbstractFile, ForeignZipArchive, PlainFile, PlainNioFile, VirtualFile}
import scala.reflect.internal.FatalError
import scala.tools.nsc.{CacheManager, CloseableRegistry, Settings}
import scala.tools.nsc.util.ClassPath

import com.sun.source.util.JavacTask

/** The classes of the JDK and of the module path, as javac resolves them for a set of its own options.
 *
 *  Which release of the platform is seen (`--release`), which JDK it comes from (`--system`), which
 *  modules are resolved (`--module-path`, `--add-modules`, `--limit-modules`), what they contain
 *  (`--patch-module`) and which of their packages are exported (`exports` in their descriptors,
 *  `--add-exports`) is all decided by javac, so that the options mean here what they mean there.
 *
 *  javac's file manager does not take `--release`, which is implemented by the compiler around it.
 *  This classpath therefore asks a compilation task of javac for its modules, packages and classes,
 *  and for the file each class was read from.
 *
 *  The packages that a module does not export are listed too, because the class files of exported
 *  packages refer to them (`jdk.incubator.vector` to `jdk.internal.vm.vector`). Rejecting a reference
 *  from source to such a package, as javac does, is left to a check that asks `isExported`.
 *
 *  @param options     Options of javac.
 *  @param fileManager The file manager of the tool that embeds the compiler, if it supplies one. It may
 *                     already hold a module path or a system location, and is not closed here.
 */
final class JavacPlatformClassPath(options: List[String], fileManager: Option[JavaFileManager]) extends ClassPath with NoSourcePaths with Closeable {
  import JavacPlatformClassPath._

  private[this] val compiler = ToolProvider.getSystemJavaCompiler match {
    case null => throw new FatalError("-Yclasspath-file-manager needs the Java compiler (module jdk.compiler) at run time")
    case c => c
  }
  private[this] val ownFileManager = if (fileManager.isEmpty) compiler.getStandardFileManager(null, null, null) else null
  private[this] val usedFileManager = fileManager.getOrElse(ownFileManager)

  private[this] val errors = mutable.ListBuffer.empty[String]

  /** What javac had to say about the options. */
  def problems: List[String] = errors.toList

  // javac's symbol table is not thread-safe. All use of `elements` holds the monitor of this classpath.
  private[this] val elements: Elements = {
    // A task resolves modules only once it has something to compile.
    val nothing = new SimpleJavaFileObject(URI.create("string:///Nothing.java"), JavaFileObject.Kind.SOURCE) {
      override def getCharContent(ignoreEncodingErrors: Boolean): CharSequence = "class Nothing {}"
    }
    val listener = new DiagnosticListener[JavaFileObject] {
      def report(d: Diagnostic[_ <: JavaFileObject]): Unit = if (d.getKind == Diagnostic.Kind.ERROR) errors += d.getMessage(null)
    }
    try {
      val task = compiler.getTask(null, usedFileManager, listener, options.asJava, null, java.util.Collections.singletonList(nothing)).asInstanceOf[JavacTask]
      task.analyze()
      task.getElements
    } catch {
      case e @ (_: IllegalArgumentException | _: IllegalStateException) =>
        errors += e.getMessage
        null
    }
  }

  private[this] val archives = new ConcurrentHashMap[FileSystem, ForeignZipArchive]

  private def wrap(fileName: String, obj: JavaFileObject): AbstractFile = {
    val path: JPath = usedFileManager match {
      case standard: StandardJavaFileManager =>
        try standard.asPath(obj) catch { case _: UnsupportedOperationException | _: IllegalArgumentException => null }
      case _ => null
    }
    if (path == null) {
      // A file object says nothing of its size, which the classfile parser asks for.
      lazy val bytes = { val in = obj.openInputStream(); try in.readAllBytes() finally in.close() }
      new VirtualFile(fileName, obj.getName) {
        override def input = new ByteArrayInputStream(bytes)
        override def lastModified = obj.getLastModified
        override def sizeOption = Some(bytes.length)
      }
    }
    else if (path.getFileSystem eq java.nio.file.FileSystems.getDefault) new PlainFile(new scala.reflect.io.File(path.toFile))
    else if (path.getFileSystem.provider.getScheme == "jar" && fileName.endsWith(".class")) {
      // A class of a JAR on the module path. Zinc finds the JAR through the type of the file.
      val archive = archives.computeIfAbsent(path.getFileSystem, _ => {
        val ssp = obj.toUri.getRawSchemeSpecificPart
        new ForeignZipArchive(new JFile(URI.create(ssp.substring(0, ssp.indexOf("!/")))))
      })
      new archive.Member(path.toString.stripPrefix("/"), () => obj.openInputStream(), () => obj.getLastModified, () => Files.size(path).toInt)
    }
    // A class of the JDK image or of `ct.sym`, as `JrtClassPath` and `CtSymClassPath` give it.
    else new PlainNioFile(path)
  }

  private final class Package(val name: String) {
    val subpackages = mutable.LinkedHashSet.empty[String]
    var exported = false
    // Of a package that no module exports, only the name and the module are known until it is asked for.
    var module: ModuleElement = null
    private[this] var myElement: PackageElement = null
    def element: PackageElement = {
      if (myElement == null && module != null) myElement = elements.getPackageElement(module, name)
      myElement
    }
    def exportAs(element: PackageElement): Unit = {
      exported = true
      myElement = element
    }

    lazy val packageEntries: Seq[PackageEntry] = subpackages.iterator.map(PackageEntryImpl(_)).toVector

    lazy val topLevel: Map[String, TypeElement] = element match {
      case null => Map.empty
      case element => element.getEnclosedElements.asScala.collect { case t: TypeElement => t.getSimpleName.toString -> t }.toMap
    }

    lazy val classEntries: Seq[ClassFileEntry] =
      topLevel.valuesIterator.flatMap(fileOf).map(ClassFileEntryImpl(_)).toVector
  }

  private[this] val classFiles = mutable.HashMap.empty[TypeElement, Option[AbstractFile]]

  private def fileOf(tpe: TypeElement): Option[AbstractFile] = classFiles.getOrElseUpdate(tpe,
    getFileObjectOf.invoke(elements, tpe) match {
      case obj: JavaFileObject =>
        // The API of an older release is stored in `ct.sym` as `.sig` files.
        val name = obj.getName
        val ext = if (name.endsWith(".sig") || name.endsWith(".sig)")) ".sig" else ".class"
        Some(wrap(binarySimpleName(tpe) + ext, obj))
      case _ => None
    })

  private def binarySimpleName(tpe: TypeElement): String = tpe.getEnclosingElement match {
    case outer: TypeElement => binarySimpleName(outer) + "$" + tpe.getSimpleName
    case _ => tpe.getSimpleName.toString
  }

  private[this] lazy val index: java.util.HashMap[String, Package] = {
    val packages = new java.util.HashMap[String, Package]
    def packageNamed(name: String): Package = packages.get(name) match {
      case null =>
        val pkg = new Package(name)
        packages.put(name, pkg)
        if (name != ClassPath.RootPackage) packageNamed(PackageNameUtils.separatePkgAndClassNames(name)._1).subpackages += name
        pkg
      case pkg => pkg
    }
    packageNamed(ClassPath.RootPackage)
    if (elements != null) {
      val modules = elements.getAllModuleElements.asScala.toList
      for (module <- modules; directive <- module.getDirectives.asScala) directive match {
        case exports: ModuleElement.ExportsDirective if exports.getTargetModules == null =>
          packageNamed(exports.getPackage.getQualifiedName.toString).exportAs(exports.getPackage)
        case _ =>
      }
      for (module <- modules if !module.isUnnamed; name <- concealedPackages(module)) {
        val pkg = packageNamed(name)
        if (!pkg.exported && pkg.module == null) pkg.module = module
      }
      // javac checks these when it resolves a name, and does not add them to the descriptor of the module.
      for (AddExports(moduleName, packageName) <- addExports(options)) {
        val module = elements.getModuleElement(moduleName)
        val pkg = if (module == null) null else elements.getPackageElement(module, packageName)
        if (pkg != null) packageNamed(packageName).exportAs(pkg)
      }
    }
    packages
  }

  // All packages of a module are named in its descriptor. That of an older release (`ct.sym`) cannot be
  // read, and holds little but the exported packages.
  private def concealedPackages(module: ModuleElement): Iterable[String] =
    try getFileObjectOf.invoke(elements, module) match {
      case obj: JavaFileObject =>
        val in = obj.openInputStream()
        try java.lang.module.ModuleDescriptor.read(in).packages.asScala finally in.close()
      case _ => Nil
    } catch {
      case _: java.lang.reflect.InvocationTargetException | _: java.io.IOException | _: java.lang.module.InvalidModuleDescriptorException => Nil
    }

  /** Is the package exported to code on the classpath, by its module or by `--add-exports`? */
  def isExported(pkg: String): Boolean = synchronized {
    index.get(pkg) match {
      case null => false
      case pkg => pkg.exported
    }
  }

  private[nsc] def hasPackage(pkg: PackageName): Boolean = synchronized(index.containsKey(pkg.dottedString))

  private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] = synchronized {
    index.get(inPackage.dottedString) match {
      case null => Nil
      case pkg => pkg.packageEntries
    }
  }

  private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = synchronized {
    index.get(inPackage.dottedString) match {
      case null => Nil
      case pkg => pkg.classEntries
    }
  }

  private[nsc] def list(inPackage: PackageName): ClassPathEntries = synchronized {
    index.get(inPackage.dottedString) match {
      case null => ClassPathEntries.empty
      case pkg => ClassPathEntries(pkg.packageEntries, pkg.classEntries)
    }
  }

  def findClassFile(className: String): Option[AbstractFile] = synchronized {
    val (pkgName, simpleName) = PackageNameUtils.separatePkgAndClassNames(className)
    index.get(pkgName) match {
      case null => None
      case pkg =>
        def enclosed(outer: TypeElement, name: String): Option[TypeElement] =
          outer.getEnclosedElements.asScala.collectFirst { case t: TypeElement if t.getSimpleName.contentEquals(name) => t }
        // A `$` separates a nested class from its outer class, or is part of a name.
        def nested(lookup: String => Option[TypeElement], names: List[String]): Option[TypeElement] =
          (1 to names.length).iterator.flatMap { n =>
            lookup(names.take(n).mkString("$")).flatMap { found =>
              val rest = names.drop(n)
              if (rest.isEmpty) Some(found) else nested(enclosed(found, _), rest)
            }
          }.nextOption()
        pkg.topLevel.get(simpleName).orElse(nested(pkg.topLevel.get, simpleName.split('$').toList)).flatMap(fileOf)
    }
  }

  def asURLs: Seq[URL] = Nil
  def asClassPathStrings: Seq[String] = Nil

  def close(): Unit = if (ownFileManager != null) ownFileManager.close()

  override def toString: String = s"JavacPlatformClassPath(${options.mkString(" ")})"
}

object JavacPlatformClassPath {
  // Since Java 18. Before that, nothing public says which file a class of a javac task was read from.
  private val getFileObjectOf: java.lang.reflect.Method =
    try classOf[Elements].getMethod("getFileObjectOf", classOf[Element])
    catch { case _: NoSuchMethodException => null }

  /** Whether javac can stand in for `JrtClassPath` and `CtSymClassPath` under these settings.
   *  Before Java 9 the platform has no modules to ask for packages, and `-Yrelease` has no
   *  counterpart in javac.
   */
  def isSupported(settings: Settings): Boolean =
    getFileObjectOf != null && settings.releaseValue.forall(_.toInt >= 9) && settings.unsafe.valueSetByUser.isEmpty

  /** The options that javac is given: `-release`, `-system`, and those of `-Yclasspath-javac-options`. */
  def options(settings: Settings): List[String] =
    settings.releaseValue.filter(_.toInt != Runtime.version().feature()).toList.flatMap(List("--release", _)) :::
      settings.systemPathValue.toList.flatMap(List("--system", _)) :::
      settings.YclasspathJavacOptions.value.split("\\s+").toList.filter(_.nonEmpty)

  def create(settings: Settings, supplied: Option[JavaFileManager], registry: CloseableRegistry): ClassPath = {
    val opts = options(settings)
    val caching = !settings.YdisableFlatCpCaching.value || settings.YforceFlatCpCaching.value
    val classPath =
      if (supplied.isEmpty && caching && !opts.exists(namesFiles))
        // Nothing but the running JDK is read, which does not change.
        registry.acquire(CacheManager.ClasspathFileManager, CacheKey(("javac", opts)), Nil)(new JavacPlatformClassPath(opts, None))
      else {
        val result = new JavacPlatformClassPath(opts, supplied)
        registry.registerCloseable(result)
        result
      }
    classPath.problems.foreach(problem => settings.errorFn(s"javac does not accept the options ${opts.mkString(" ")}: $problem"))
    classPath
  }

  private def namesFiles(option: String): Boolean =
    List("--system", "--module-path", "-p", "--upgrade-module-path", "--patch-module", "--module-source-path").exists { name =>
      option == name || option.startsWith(name + "=")
    }

  private final case class AddExports(module: String, pkg: String)

  /** The packages that `--add-exports` exports to the unnamed module. */
  private def addExports(options: List[String]): List[AddExports] = {
    def parse(value: String): Option[AddExports] = {
      val slash = value.indexOf('/')
      val eq = value.indexOf('=')
      if (slash > 0 && eq > slash && value.substring(eq + 1).split(',').contains("ALL-UNNAMED"))
        Some(AddExports(value.substring(0, slash), value.substring(slash + 1, eq)))
      else None
    }
    options match {
      case "--add-exports" :: value :: rest => parse(value).toList ::: addExports(rest)
      case option :: rest if option.startsWith("--add-exports=") => parse(option.stripPrefix("--add-exports=")).toList ::: addExports(rest)
      case _ :: rest => addExports(rest)
      case Nil => Nil
    }
  }
}
