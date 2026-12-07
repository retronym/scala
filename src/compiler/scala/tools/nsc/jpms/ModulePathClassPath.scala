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

import java.io.File.pathSeparator
import java.lang.module.{FindException, ModuleFinder}
import java.net.URL
import java.nio.file.{Path, Paths}

import scala.jdk.CollectionConverters._
import scala.tools.nsc.Settings
import scala.tools.nsc.classpath._
import scala.tools.nsc.io.AbstractFile
import scala.tools.nsc.util.{ClassPath, ClassRepresentation}

/** The class path under `-Yjpms`.
 *
 *  The classes of the system modules, of the module path and of `--patch-module` are those that javac finds
 *  (`JavacPlatformClassPath`), each tagged with its module. Class path entries are in the unnamed module, except
 *  the output directory, whose classes belong to the module being compiled.
 *
 *  Lookup is flat: a class is found in the first entry that contains it, whether or not the accessing module
 *  can read the module of that entry. Accessibility is checked afterwards against the module graph, which is
 *  resolved by `java.lang.module.Configuration` for each run.
 */
final class ModulePathClassPath private (underlying: AggregateClassPath, resolver: ModuleGraphResolver) extends ClassPath with ModuleResolver {
  def resolve(sourceModule: Option[java.lang.module.ModuleDescriptor]): ModuleTable =
    new GraphModuleTable(resolveGraph(sourceModule))

  private[nsc] def resolveGraph(sourceModule: Option[java.lang.module.ModuleDescriptor]): ResolvedModuleGraph =
    resolver.resolve(sourceModule.orNull)

  def entries: Seq[ClassPath] = underlying.aggregates

  private[nsc] def hasPackage(pkg: PackageName): Boolean = underlying.hasPackage(pkg)
  private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] = underlying.packages(inPackage)
  private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = underlying.classes(inPackage)
  private[nsc] def sources(inPackage: PackageName): Seq[SourceFileEntry] = underlying.sources(inPackage)
  private[nsc] def list(inPackage: PackageName): ClassPathEntries = underlying.list(inPackage)
  override def findClass(className: String): Option[ClassRepresentation] = underlying.findClass(className)
  def findClassFile(className: String): Option[AbstractFile] = underlying.findClassFile(className)
  def asURLs: Seq[URL] = underlying.asURLs
  def asClassPathStrings: Seq[String] = underlying.asClassPathStrings
  def asSourcePathString: String = underlying.asSourcePathString
  override def toString = s"ModulePathClassPath(${underlying.aggregates.mkString(", ")})"
}

object ModulePathClassPath {
  /** @param containers the ordinary class path of the compilation: the system classes, class path and source path */
  def apply(settings: Settings, containers: Seq[ClassPath]): ModulePathClassPath = {
    def findModules: ModuleFinder = {
      val modulePath = settings.modulePath.value.split(pathSeparator).iterator.filter(_.nonEmpty).map(Paths.get(_)).toList
      // A module path entry that is not a module, such as a jar whose automatic module name can't be derived from
      // its file name (`foo_2.13-1.0.jar`: "2" is not a Java identifier), is an error, as with javac. It is skipped
      // rather than failing the whole module path.
      val validModulePath = modulePath.filter { p =>
        try { ModuleFinder.of(p).findAll(); true }
        catch {
          case ex: FindException =>
            settings.errorFn(s"module path entry $p: ${ex.getMessage}${Option(ex.getCause).fold("")(c => s" (${c.getMessage})")}")
            false
        }
      }
      ModuleFinder.of(validModulePath: _*)
    }
    // The module path is read once, by javac's file manager, when it is read apart from the JDK.
    val modulePathFinder = containers.collectFirst { case m: JavacModulePathClassPath => m } match {
      case Some(javac) => FixedModuleFinder.newModuleFinder(javac.descriptors.asJava)
      case None        => findModules
    }

    // The system modules, for resolution: those that javac observes, less those of the module path, whose own
    // descriptors say which of them are automatic.
    val systemFinder = containers.collectFirst { case j: JavacPlatformClassPath => j } match {
      case Some(javac) =>
        val onModulePath = modulePathFinder.findAll().asScala.map(_.descriptor.name).toSet
        FixedModuleFinder.newModuleFinder((javac.moduleDescriptors -- onModulePath).values.toList.asJava)
      case None =>
        settings.releaseValue.foreach(release => settings.errorFn(s"-release $release cannot be used with -Yjpms: Java SE $release has no module system"))
        ModuleFinder.ofSystem()
    }
    val patches = JpmsSettings.patches(settings)

    // Build tools put the output directory on the class path, so that the compiler sees classes from earlier
    // (incremental) compilations. Those belong to the module being compiled, not to the unnamed module.
    // One class path of a file manager can cover the output directory together with its neighbours.
    val outputDirs = JpmsSettings.outputDirs(settings)
    // Resolving a real path asks the file system about every directory above it. An output directory is not
    // an archive, so the class path entries that are need not be resolved.
    def isArchive(path: Path) = { val name = path.getFileName; name != null && (name.toString.endsWith(".jar") || name.toString.endsWith(".zip")) }
    val archiveOutput = outputDirs.exists(isArchive)
    def hasOutputDir(cp: ClassPath) = outputDirs.nonEmpty && cp.asClassPathStrings.exists { p =>
      val path = Paths.get(p)
      (archiveOutput || !isArchive(path)) && outputDirs(JpmsSettings.realPath(path))
    }
    def moduleOfOutput(file: AbstractFile): String = file.file match {
      case null => ""
      case f    => if (outputDirs.exists(JpmsSettings.realPath(f.toPath).startsWith(_))) ModuleTable.CurrentModule else ""
    }
    val entries = containers.map { cp =>
      if (hasOutputDir(cp)) new ModuleTaggedClassPath(cp, "class output", moduleOfOutput) else cp
    }

    val aggregate = AggregateClassPath(entries.toIndexedSeq)
    val patchRoots: Seq[(Path, String)] = patches.toSeq.flatMap { case (module, paths) => paths.map(p => (Paths.get(p).toAbsolutePath.normalize, module)) }
    val patchModuleOfSource: java.util.function.Function[Path, String] = { path =>
      patchRoots.collectFirst { case (root, module) if path.startsWith(root) => module }.orNull
    }
    val resolver = new ModuleGraphResolver(systemFinder, modulePathFinder, JpmsSettings.classOutput(settings),
      JpmsSettings.addModules(settings).asJava, settings.addExports.value.asJava, settings.addReads.value.asJava, patchModuleOfSource)
    new ModulePathClassPath(aggregate, resolver)
  }
}

/** Tags the classes of `underlying` with their module. Sources are left alone, their module is determined per run. */
private final class ModuleTaggedClassPath(val underlying: ClassPath, description: String, moduleOf: AbstractFile => String) extends ClassPath {
  private def tag(entry: ClassFileEntry): ClassFileEntry = JpmsClassFileEntry(entry.file, moduleOf(entry.file))
  private def tag(entry: ClassRepresentation): ClassRepresentation = entry match {
    case c: ClassFileEntry => tag(c)
    case other             => other
  }

  private[nsc] def hasPackage(pkg: PackageName): Boolean = underlying.hasPackage(pkg)
  private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] = underlying.packages(inPackage)
  private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = underlying.classes(inPackage).map(tag(_: ClassFileEntry))
  private[nsc] def sources(inPackage: PackageName): Seq[SourceFileEntry] = underlying.sources(inPackage)
  private[nsc] def list(inPackage: PackageName): ClassPathEntries = {
    val entries = underlying.list(inPackage)
    ClassPathEntries(entries.packages, entries.classesAndSources.map(tag(_: ClassRepresentation)))
  }
  override def findClass(className: String): Option[ClassRepresentation] = underlying.findClass(className).map(tag(_: ClassRepresentation))
  def findClassFile(className: String): Option[AbstractFile] = underlying.findClassFile(className)
  def asURLs: Seq[URL] = underlying.asURLs
  def asClassPathStrings: Seq[String] = underlying.asClassPathStrings
  def asSourcePathString: String = underlying.asSourcePathString
  override def toString = s"$underlying ($description)"
}

private[nsc] final case class JpmsClassFileEntry(file: AbstractFile, override val jpmsModuleName: String) extends ClassFileEntry {
  override def fileName: String = file.name
  override lazy val name: String = FileUtils.stripClassExtension(file.name)
  override def binary: Option[AbstractFile] = Some(file)
  override def source: Option[AbstractFile] = None
}

/** Interpretation of the JPMS settings shared by both class path implementations. */
private[nsc] object JpmsSettings {
  private val EqualsPattern = """(.*)=(.*)""".r

  /** `--add-modules` options, each a comma separated list. */
  def addModules(s: Settings): List[String] = s.addModules.value.flatMap(_.split(',')).map(_.trim).filter(_.nonEmpty)

  /** `--patch-module` options: module name to the paths patched into it, in order. */
  def patches(s: Settings): Map[String, List[String]] =
    s.patchModule.value.map {
      case EqualsPattern(module, paths) => (module, paths.split(pathSeparator).toList.filter(_.nonEmpty))
      case arg                          => throw new IllegalArgumentException(s"Unable to parse --patch-module $arg")
    }.groupBy(_._1).view.mapValues(_.flatMap(_._2)).toMap

  /** Where the modules of the module path and the patches are, under `-Yjpms`. */
  def moduleUrls(s: Settings): Seq[URL] =
    if (!s.Yjpms.value) Nil
    else {
      val modulePath = s.modulePath.value.split(pathSeparator).iterator.filter(_.nonEmpty).map(Paths.get(_)).toList
      val modules =
        try ModuleFinder.of(modulePath: _*).findAll().asScala.toList.sortBy(_.descriptor.name).flatMap(ref => Option(ref.location.orElse(null)).map(_.toURL))
        catch { case _: FindException => Nil }
      patches(s).values.flatten.map(Paths.get(_).toUri.toURL).toList ::: modules
    }

  /** The compiler's output directories, as absolute paths. */
  def outputDirs(s: Settings): Set[Path] =
    (s.outputDirs.getSingleOutput.toList ++ s.outputDirs.outputs.map(_._2))
      .flatMap(f => Option(f.file)).map(f => realPath(f.toPath)).toSet

  /** A file manager names files by their real path. */
  def realPath(path: Path): Path =
    try path.toRealPath() catch { case _: java.io.IOException => path.toAbsolutePath.normalize }

  def classOutput(s: Settings): ClassOutput = {
    val singleOutput = s.outputDirs.getSingleOutput.get
    if (singleOutput.file != null)
      new ClassOutput.OutputPathClassOutput(singleOutput.file.toPath)
    else
      new ClassOutput.SupplierClassOutput(() => {
        val file = singleOutput.lookupName("module-info.class", directory = false)
        if (file == null) null else file.toByteArray
      })
  }
}
