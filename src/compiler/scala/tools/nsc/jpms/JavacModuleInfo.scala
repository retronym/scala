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

package scala.tools.nsc.jpms

import java.io.{ByteArrayOutputStream, OutputStream}
import java.lang.module.ModuleDescriptor
import java.net.URI
import javax.tools.{Diagnostic, DiagnosticListener, FileObject, ForwardingJavaFileManager, JavaFileManager, JavaFileObject, SimpleJavaFileObject, StandardJavaFileManager, ToolProvider}

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.reflect.internal.util.SourceFile

import com.sun.source.tree.{ExportsTree, OpensTree, RequiresTree}
import com.sun.source.util.{JavacTask, Trees}

/** A `module-info.java` among the sources, which javac reads and compiles.
 *
 *  The compiler itself needs to know what the module requires, exports and opens, to resolve the module graph
 *  of the run. The rest of the declaration, and what is checked about it, is javac's business.
 */
object JavacModuleInfo {
  final val FileName = "module-info.java"

  /** Something javac reports, at an offset in the source, or -1. */
  final case class Problem(offset: Int, message: String)

  /** @param name       the name of the module, or the empty string if the file does not declare one
   *  @param offset     where the declaration starts
   *  @param descriptor what module resolution needs of the declaration: its dependences, exports and opens.
   *                    `requires static` is mandatory at compile time, as for javac.
   */
  final case class Declaration(name: String, offset: Int, descriptor: Option[ModuleDescriptor], problems: List[Problem])

  private def compiler = ToolProvider.getSystemJavaCompiler

  private def fileObject(source: SourceFile): JavaFileObject = {
    // javac checks that a module is declared in a file of this name.
    val uri = if (source.file.file != null) source.file.file.toURI else URI.create("string:///" + FileName)
    new SimpleJavaFileObject(uri, JavaFileObject.Kind.SOURCE) {
      override def getCharContent(ignoreEncodingErrors: Boolean): CharSequence = new String(source.content)
    }
  }

  private final class Problems extends DiagnosticListener[JavaFileObject] {
    val errors = mutable.ListBuffer.empty[Problem]
    def report(d: Diagnostic[_ <: JavaFileObject]): Unit =
      if (d.getKind == Diagnostic.Kind.ERROR) errors += Problem(d.getPosition.toInt, d.getMessage(null))
  }

  private final class Parsed(val declaration: Declaration) extends AutoCloseable { def close(): Unit = () }

  /** The declaration, as javac's parser reads it. What the parser makes of a text does not change, so the cache
   *  manager keeps it: a module declaration is rarely the file that was edited.
   */
  def parse(source: SourceFile, registry: scala.tools.nsc.CloseableRegistry): Declaration =
    registry.acquire(scala.tools.nsc.CacheManager.ModuleDeclaration, (source.file.path, new String(source.content)), Nil)(new Parsed(parse(source))).declaration

  /** The declaration, as javac's parser reads it. Nothing it refers to has to exist. */
  def parse(source: SourceFile): Declaration = {
    val problems = new Problems
    val task = compiler.getTask(null, null, problems, java.util.List.of("-proc:none"), null, java.util.List.of(fileObject(source))).asInstanceOf[JavacTask]
    val units = task.parse().asScala.toList
    units.headOption.flatMap(unit => Option(unit.getModule).map(unit -> _)) match {
      case None =>
        if (problems.errors.isEmpty) problems.errors += Problem(0, "module declaration expected")
        Declaration("", 0, None, problems.errors.toList)
      case Some((unit, module)) =>
        val name = module.getName.toString
        val offset = Trees.instance(task).getSourcePositions.getStartPosition(unit, module).toInt
        def names(trees: java.util.List[_ <: com.sun.source.tree.Tree]): java.util.Set[String] =
          if (trees == null) null else trees.asScala.iterator.map(_.toString).toSet.asJava
        val descriptor =
          try {
            val builder = if (module.getModuleType == com.sun.source.tree.ModuleTree.ModuleKind.OPEN) ModuleDescriptor.newOpenModule(name) else ModuleDescriptor.newModule(name)
            module.getDirectives.asScala.foreach {
              case requires: RequiresTree =>
                val modifiers = if (requires.isTransitive) java.util.Set.of(ModuleDescriptor.Requires.Modifier.TRANSITIVE) else java.util.Set.of[ModuleDescriptor.Requires.Modifier]()
                builder.requires(modifiers, requires.getModuleName.toString)
              case exports: ExportsTree =>
                val targets = names(exports.getModuleNames)
                if (targets == null) builder.exports(exports.getPackageName.toString) else builder.exports(exports.getPackageName.toString, targets)
              case opens: OpensTree if module.getModuleType != com.sun.source.tree.ModuleTree.ModuleKind.OPEN =>
                val targets = names(opens.getModuleNames)
                if (targets == null) builder.opens(opens.getPackageName.toString) else builder.opens(opens.getPackageName.toString, targets)
              case _ =>
            }
            Some(builder.build())
          } catch {
            // The builder rejects what javac's parser lets through, such as a duplicate directive.
            case ex @ (_: IllegalArgumentException | _: IllegalStateException) =>
              if (problems.errors.isEmpty) problems.errors += Problem(offset, s"invalid module declaration: ${ex.getMessage}")
              None
          }
        Declaration(name, offset, descriptor, problems.errors.toList)
    }
  }

  /** The `module-info.class` that javac writes for the declaration, or what it reports instead.
   *
   *  @param moduleClasses where the classes of the module are, for javac to check the declaration against
   *  @param options       the options of javac that say where other modules are found
   *  @param jarIndexes    the index of a module path JAR, or null for a JAR that javac is to read. None if no JAR is read through an index.
   */
  def compile(source: SourceFile, moduleName: String, moduleClasses: java.nio.file.Path, options: List[String], jarIndexes: Option[java.nio.file.Path => scala.tools.nsc.classpath.JarIndex] = None): Either[List[Problem], Array[Byte]] = {
    val problems = new Problems
    val standard: StandardJavaFileManager = compiler.getStandardFileManager(problems, null, null)
    // With indexes, the module path is given to the file manager and not to javac as an option.
    val modulePathAt = options.indexOf("--module-path")
    val (underlying: JavaFileManager, javacOptions) = jarIndexes match {
      case Some(index) if modulePathAt >= 0 =>
        val indexed = new scala.tools.nsc.classpath.IndexedJavaFileManager(standard, (jar: java.nio.file.Path) => index(jar))
        val entries = options(modulePathAt + 1).split(java.io.File.pathSeparator).iterator.filter(_.nonEmpty).map(java.nio.file.Paths.get(_)).toList
        indexed.setModulePath(entries.asJava)
        (indexed, options.take(modulePathAt) ::: options.drop(modulePathAt + 2))
      case _ => (standard, options)
    }
    var written: ByteArrayOutputStream = null
    val fileManager = new ForwardingJavaFileManager[JavaFileManager](underlying) {
      override def getJavaFileForOutput(location: JavaFileManager.Location, className: String, kind: JavaFileObject.Kind, sibling: FileObject): JavaFileObject =
        new SimpleJavaFileObject(URI.create("mem:///" + className.replace('.', '/') + kind.extension), kind) {
          override def openOutputStream(): OutputStream = {
            val out = new ByteArrayOutputStream
            if (className == "module-info") written = out
            out
          }
        }
    }
    try {
      val all = "-proc:none" :: "-implicit:none" :: "--patch-module" :: s"$moduleName=$moduleClasses" :: javacOptions
      val ok = compiler.getTask(null, fileManager, problems, all.asJava, null, java.util.List.of(fileObject(source))).call()
      if (ok && written != null) Right(written.toByteArray)
      else Left(if (problems.errors.isEmpty) List(Problem(-1, "javac did not write module-info.class")) else problems.errors.toList)
    } catch {
      case ex: IllegalArgumentException => Left(List(Problem(-1, ex.getMessage)))
    } finally underlying.close()
  }

  /** The options of javac that say where the modules of the settings are found. */
  def options(settings: scala.tools.nsc.Settings): List[String] = {
    def option(name: String, value: String) = if (value.isEmpty) Nil else List(name, value)
    settings.releaseValue.filter(_.toInt != Runtime.version().feature()).toList.flatMap(List("--release", _)) :::
      settings.systemPathValue.toList.flatMap(List("--system", _)) :::
      option("--module-path", settings.modulePath.value) :::
      option("--upgrade-module-path", settings.upgradeModulePath.value) :::
      option("--limit-modules", settings.limitModules.value.mkString(",")) :::
      option("--add-modules", settings.addModules.value.mkString(",")) :::
      settings.patchModule.value.flatMap(option("--patch-module", _)) :::
      settings.addReads.value.flatMap(option("--add-reads", _)) :::
      settings.addExports.value.flatMap(option("--add-exports", _))
  }
}
