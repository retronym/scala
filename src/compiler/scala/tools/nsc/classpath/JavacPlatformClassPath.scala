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
import javax.lang.model.element.{ModuleElement, PackageElement, TypeElement}
import javax.lang.model.util.Elements
import javax.tools.{Diagnostic, DiagnosticListener, JavaFileManager, JavaFileObject, SimpleJavaFileObject, StandardJavaFileManager, StandardLocation, ToolProvider}

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.reflect.io.{AbstractFile, ForeignZipArchive, PlainFile, PlainNioFile, VirtualFile}
import scala.reflect.internal.FatalError
import scala.tools.nsc.{CacheManager, CloseableRegistry, Settings}
import scala.tools.nsc.jpms.JpmsClassFileEntry
import scala.tools.nsc.util.ClassPath

import com.sun.source.util.JavacTask

/** The classes of the JDK and of the module path, as javac finds them for a set of its own options.
 *
 *  Which release of the platform is seen (`--release`), which JDK it comes from (`--system`), which
 *  modules are observable (`--module-path`, `--upgrade-module-path`, `--limit-modules`) and what they
 *  contain (`--patch-module`) is decided by javac, so that the options mean here what they mean there.
 *
 *  javac's file manager does not take `--release`, which is implemented by the compiler around it.
 *  This classpath therefore asks a compilation task of javac for its modules, packages and classes,
 *  and for the file each class was read from.
 *
 *  Every class is tagged with its module, and the packages that a module does not export are listed
 *  too: the class files of exported packages refer to them (`jdk.incubator.vector` to
 *  `jdk.internal.vm.vector`), and whether a reference from source is allowed depends on the module
 *  graph of the run, which `scala.tools.nsc.jpms.ModuleTable` answers.
 *
 *  @param options     Options of javac.
 *  @param fileManager The file manager of the tool that embeds the compiler, if it supplies one. It may
 *                     already hold a module path or a system location, and is not closed here.
 *  @param urls        Where the module path and the patches are, for class loaders of macros.
 */
final class JavacPlatformClassPath(options: List[String], fileManager: Option[JavaFileManager], urls: Seq[URL] = Nil) extends ClassPath with NoSourcePaths with Closeable {
  private[this] val compiler = ToolProvider.getSystemJavaCompiler match {
    case null => throw new FatalError("The compiler needs the Java compiler (module jdk.compiler) at run time, to find the classes of the JDK")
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
    // A class of the JDK image or of `ct.sym`.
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

    lazy val moduleName: String = element match {
      case null => ""
      case element => elements.getModuleOf(element) match {
        case null => ""
        case module => module.getQualifiedName.toString
      }
    }

    lazy val classEntries: Seq[ClassFileEntry] =
      topLevel.valuesIterator.flatMap(fileOf).map(JpmsClassFileEntry(_, moduleName)).toVector
  }

  // The description of an older release holds the classes outside its API that classes of the API extend or,
  // being sealed, permit (`jdk.jfr.internal.Control`, `jdk.internal.foreign.AbstractMemorySegmentImpl`), in
  // packages that no module descriptor of that release names. They are found by following those references
  // from every class, which reads the header of each, and from there the signatures of members as well
  // (`jdk.internal.access.foreign.UnmapperProxy`).
  private def enterPackagesOfRelatedClasses(): Unit = {
    import javax.lang.model.`type`.{ArrayType, DeclaredType, TypeMirror}
    import javax.lang.model.element.{ExecutableElement, VariableElement}
    val pending = mutable.Queue.empty[(Package, Boolean)]
    index.values.forEach(pkg => pending += ((pkg, false)))
    def visit(tpe: TypeElement, outsideApi: Boolean): Unit = {
      def signature(member: javax.lang.model.element.Element): List[TypeMirror] = member match {
        case method: ExecutableElement => method.getReturnType :: method.getParameters.asScala.toList.map(_.asType) ::: method.getThrownTypes.asScala.toList
        case field: VariableElement    => field.asType :: Nil
        case _                         => Nil
      }
      val related = tpe.getSuperclass :: tpe.getInterfaces.asScala.toList ::: tpe.getPermittedSubclasses.asScala.toList :::
        (if (outsideApi) tpe.getEnclosedElements.asScala.toList.flatMap(signature) else Nil)
      related.map { case array: ArrayType => array.getComponentType case other => other }.foreach {
        case declared: DeclaredType =>
          val pkg = elements.getPackageOf(declared.asElement)
          if (pkg != null) {
            // It may be known already as the parent of another package.
            val entered = packageNamed(pkg.getQualifiedName.toString)
            if (entered.element == null) {
              entered.module = elements.getModuleOf(pkg)
              pending += ((entered, true))
            }
          }
        case _ =>
      }
      tpe.getEnclosedElements.asScala.foreach { case nested: TypeElement => visit(nested, outsideApi) case _ => }
    }
    while (pending.nonEmpty) {
      val (pkg, outsideApi) = pending.dequeue()
      if (pkg.element != null) pkg.topLevel.valuesIterator.foreach(visit(_, outsideApi))
    }
  }

  private[this] val classFiles = mutable.HashMap.empty[TypeElement, Option[AbstractFile]]

  private def fileOf(tpe: TypeElement): Option[AbstractFile] = classFiles.getOrElseUpdate(tpe,
    elements.getFileObjectOf(tpe) match {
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

  private[this] val index = new java.util.HashMap[String, Package]

  private def packageNamed(name: String): Package = index.get(name) match {
    case null =>
      val pkg = new Package(name)
      index.put(name, pkg)
      if (name != ClassPath.RootPackage) packageNamed(PackageNameUtils.separatePkgAndClassNames(name)._1).subpackages += name
      pkg
    case pkg => pkg
  }

  locally {
    packageNamed(ClassPath.RootPackage)
    if (elements != null) {
      val modules = elements.getAllModuleElements.asScala.toList
      for (module <- modules; directive <- module.getDirectives.asScala) directive match {
        case exports: ModuleElement.ExportsDirective if exports.getTargetModules == null =>
          packageNamed(exports.getPackage.getQualifiedName.toString).exportAs(exports.getPackage)
        case _ =>
      }
      // The packages that a module exports to some modules only, or opens.
      def qualified(module: ModuleElement): Iterable[String] = module.getDirectives.asScala.collect {
        case exports: ModuleElement.ExportsDirective if exports.getTargetModules != null => exports.getPackage.getQualifiedName.toString
        case opens: ModuleElement.OpensDirective => opens.getPackage.getQualifiedName.toString
      }
      for (module <- modules if !module.isUnnamed; name <- qualified(module) ++ concealedPackages(module) ++ locationPackages(module)) {
        val pkg = packageNamed(name)
        if (!pkg.exported && pkg.module == null) pkg.module = module
      }
      if (options.contains("--release")) enterPackagesOfRelatedClasses()
    }
  }

  // All packages of a module are named in its descriptor. That of an older release (`ct.sym`) cannot be
  // read, and holds little but the exported packages.
  private def concealedPackages(module: ModuleElement): Iterable[String] =
    try elements.getFileObjectOf(module) match {
      case obj: JavaFileObject =>
        val in = obj.openInputStream()
        try java.lang.module.ModuleDescriptor.read(in).packages.asScala finally in.close()
      case _ => Nil
    } catch {
      // javac throws the NullPointerException for a module of an older release.
      case _: NullPointerException | _: java.io.IOException | _: java.lang.module.InvalidModuleDescriptorException => Nil
    }

  // The descriptor of a module need not name the packages it conceals (the `jar` tool adds them, javac does not),
  // and does not name those that `--patch-module` adds. The modules of the JDK image have complete descriptors.
  private def locationPackages(module: ModuleElement): Iterable[String] = {
    val name = module.getQualifiedName.toString
    List(StandardLocation.PATCH_MODULE_PATH, StandardLocation.UPGRADE_MODULE_PATH, StandardLocation.MODULE_PATH).flatMap { locations =>
      try {
        val location = if (usedFileManager.hasLocation(locations)) usedFileManager.getLocationForModule(locations, name) else null
        if (location == null) Nil
        else usedFileManager.list(location, "", java.util.EnumSet.of(JavaFileObject.Kind.CLASS), true).asScala.iterator
          .map(obj => PackageNameUtils.separatePkgAndClassNames(usedFileManager.inferBinaryName(location, obj))._1).toSet
      } catch {
        case _: java.io.IOException | _: UnsupportedOperationException | _: IllegalArgumentException => Nil
      }
    }
  }

  /** The modules that javac observes, with the packages each exports to every module. */
  def exportedPackages: Map[String, Set[String]] = synchronized {
    if (elements == null) Map.empty
    else elements.getAllModuleElements.asScala.iterator.filterNot(_.isUnnamed).map { module =>
      module.getQualifiedName.toString -> module.getDirectives.asScala.iterator.collect {
        case exports: ModuleElement.ExportsDirective if exports.getTargetModules == null => exports.getPackage.getQualifiedName.toString
      }.toSet
    }.toMap
  }

  /** The descriptors of the modules that javac observes, as far as resolving a module graph needs them: without
   *  services, and naming only the packages that are exported or opened.
   */
  def moduleDescriptors: Map[String, java.lang.module.ModuleDescriptor] = synchronized {
    import java.lang.module.ModuleDescriptor
    import scala.util.control.NonFatal
    if (elements == null) Map.empty
    else elements.getAllModuleElements.asScala.iterator.filterNot(_.isUnnamed).flatMap { module =>
      val name = module.getQualifiedName.toString
      try {
        val builder = if (module.isOpen) ModuleDescriptor.newOpenModule(name) else ModuleDescriptor.newModule(name)
        def targets(modules: java.util.List[_ <: ModuleElement]) = modules.asScala.iterator.map(_.getQualifiedName.toString).toSet.asJava
        module.getDirectives.asScala.foreach {
          case requires: ModuleElement.RequiresDirective =>
            val modifiers = new java.util.HashSet[ModuleDescriptor.Requires.Modifier]
            if (requires.isTransitive) modifiers.add(ModuleDescriptor.Requires.Modifier.TRANSITIVE)
            if (requires.isStatic) modifiers.add(ModuleDescriptor.Requires.Modifier.STATIC)
            val required = requires.getDependency.getQualifiedName.toString
            if (required != "java.base") builder.requires(modifiers, required)
          case exports: ModuleElement.ExportsDirective =>
            val pkg = exports.getPackage.getQualifiedName.toString
            if (exports.getTargetModules == null) builder.exports(pkg) else builder.exports(pkg, targets(exports.getTargetModules))
          case opens: ModuleElement.OpensDirective if !module.isOpen =>
            val pkg = opens.getPackage.getQualifiedName.toString
            if (opens.getTargetModules == null) builder.opens(pkg) else builder.opens(pkg, targets(opens.getTargetModules))
          case _ =>
        }
        Some(name -> builder.build())
      } catch { case NonFatal(_) => None }
    }.toMap
  }

  /** The module of a package, or the empty string for a package that javac does not find in a named module. */
  def moduleOfPackage(pkg: String): String = synchronized {
    index.get(pkg) match {
      case null => ""
      case pkg => pkg.moduleName
    }
  }

  /** The names of the top-level classes that javac finds in a package. */
  def topLevelClassNames(pkg: String): Set[String] = synchronized {
    index.get(pkg) match {
      case null => Set.empty
      case pkg => pkg.topLevel.keySet
    }
  }

  /** All packages that javac finds in the observable modules. */
  def packageNames: Set[String] = synchronized(index.keySet.asScala.toSet - ClassPath.RootPackage)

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

  def asURLs: Seq[URL] = urls
  def asClassPathStrings: Seq[String] = urls.flatMap(u => if (u.getProtocol == "file") Some(new JFile(u.toURI).getPath) else None)

  def close(): Unit = if (ownFileManager != null) ownFileManager.close()

  override def toString: String = s"JavacPlatformClassPath(${options.mkString(" ")})"
}

object JavacPlatformClassPath {
  /** The classes of the platform: the JDK and, under `-Yjpms`, the module path.
   *
   *  A release before Java SE 9 has no modules for javac to say the packages of, and is read from `ct.sym`.
   *  `-Yrelease` adds packages of the running JDK to those of an older release.
   */
  def platform(settings: Settings, supplied: Option[JavaFileManager], registry: CloseableRegistry): List[ClassPath] = {
    val older = settings.releaseValue.filter(_.toInt < Runtime.version().feature())
    val ofRelease = older match {
      case Some(release) if release.toInt < 9 => CtSymClassPath(release, registry)
      case _ if modulePathApart(settings, supplied) =>
        List(create(settings, None, registry, modules = false), JavacModulePathClassPath(settings, registry))
      case _                                  => List(create(settings, supplied, registry))
    }
    val unsafe = settings.unsafe.valueSetByUser.getOrElse(Nil)
    if (older.isEmpty || unsafe.isEmpty) ofRelease
    else {
      val running = registry.acquire(CacheManager.ClasspathFileManager, CacheKey(("javac", AllSystem)), Nil)(new JavacPlatformClassPath(AllSystem, None))
      ofRelease :+ new FilteringClassPath(running, unsafe: _*)
    }
  }

  private val AllSystem = List("--add-modules", "ALL-SYSTEM")

  /** Whether the module path is read by javac's file manager, apart from the task that reads the JDK.
   *
   *  The task then depends on nothing but the JDK, so one is shared by every compiler, and a class directory on
   *  the module path does not make each compiler create a task of its own. Options that change what the
   *  system modules contain or which of them are observable still go to one task with the module path.
   */
  private def modulePathApart(settings: Settings, supplied: Option[JavaFileManager]): Boolean =
    settings.Yjpms.value && supplied.isEmpty && settings.modulePath.value.nonEmpty && settings.systemPathValue.isEmpty &&
      settings.upgradeModulePath.value.isEmpty && settings.limitModules.value.isEmpty && settings.patchModule.value.isEmpty &&
      !java.lang.Boolean.getBoolean("scalac.jpms.modulePathTask")

  /** The options that javac is given: `-release`, `-system` and, under `-Yjpms`, the options that say which modules
   *  are observable.
   *
   *  Every observable module is made a root. Which modules a compilation unit reads is not known before the
   *  parser has seen a `module-info.java`, and is decided per run by the `ModuleTable`; without `-Yjpms` the
   *  compiler does not restrict what is read at all. `--add-exports` and `--add-reads` change what may be
   *  accessed, not what is found, and are likewise left to the `ModuleTable`.
   */
  def options(settings: Settings, modules: Boolean = true): List[String] = {
    def option(name: String, value: String) = if (value.isEmpty) Nil else List(name, value)
    val jpms = settings.Yjpms.value && modules
    settings.releaseValue.filter(_.toInt != Runtime.version().feature()).toList.flatMap(List("--release", _)) :::
      settings.systemPathValue.toList.flatMap(List("--system", _)) :::
      (if (!jpms) Nil
       else option("--module-path", settings.modulePath.value) :::
         option("--upgrade-module-path", settings.upgradeModulePath.value) :::
         option("--limit-modules", settings.limitModules.value.mkString(",")) :::
         settings.patchModule.value.flatMap(option("--patch-module", _))) :::
      List("--add-modules", if (jpms && settings.modulePath.value.nonEmpty) "ALL-SYSTEM,ALL-MODULE-PATH" else "ALL-SYSTEM")
  }

  /** The files that the options name, if a change to any of them can be told from its attributes. */
  private def stableInputs(settings: Settings, registry: CloseableRegistry, modules: Boolean): Option[List[JPath]] =
    if (settings.systemPathValue.isDefined) None
    else if (!settings.Yjpms.value || !modules) Some(Nil)
    else {
      val paths = (settings.modulePath.value :: settings.upgradeModulePath.value :: settings.patchModule.value.map(v => v.substring(v.indexOf('=') + 1)))
        .flatMap(_.split(JFile.pathSeparator)).filter(_.nonEmpty).map(java.nio.file.Paths.get(_))
      if (paths.forall(registry.cacheManager.isStable)) Some(paths) else None
    }

  /** @param modules whether the task also reads the module path and the other options that name modules */
  def create(settings: Settings, supplied: Option[JavaFileManager], registry: CloseableRegistry, modules: Boolean = true): JavacPlatformClassPath = {
    val opts = options(settings, modules)
    val urls = if (modules) scala.tools.nsc.jpms.JpmsSettings.moduleUrls(settings) else Nil
    val caching = !settings.YdisableFlatCpCaching.value || settings.YforceFlatCpCaching.value
    val classPath = stableInputs(settings, registry, modules) match {
      case Some(inputs) if supplied.isEmpty && caching =>
        registry.acquire(CacheManager.ClasspathFileManager, CacheKey(("javac", opts)), inputs)(new JavacPlatformClassPath(opts, None, urls))
      case _ =>
        val result = new JavacPlatformClassPath(opts, supplied, urls)
        registry.registerCloseable(result)
        result
    }
    classPath.problems.foreach(problem => settings.errorFn(s"javac does not accept the options ${opts.mkString(" ")}: $problem"))
    classPath
  }
}
