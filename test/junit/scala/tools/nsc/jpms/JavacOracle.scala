package scala.tools.nsc.jpms

import java.io.IOException
import java.lang.module.{InvalidModuleDescriptorException, ModuleDescriptor}
import java.lang.reflect.{InvocationTargetException, Method}
import java.net.URI
import java.util.Collections
import javax.lang.model.element.{Element, ExecutableElement, ModuleElement, PackageElement, TypeElement, VariableElement}
import javax.lang.model.`type`.{ArrayType, DeclaredType, TypeMirror}
import javax.lang.model.util.Elements
import javax.tools.{Diagnostic, DiagnosticListener, JavaFileObject, SimpleJavaFileObject, ToolProvider}

import com.sun.source.util.JavacTask

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.tools.nsc.{CloseableRegistry, Settings}
import scala.tools.nsc.classpath.PackageName
import scala.tools.nsc.util.ClassPath
import scala.tools.util.PathResolver

/** Checks the compiler's reading of the JDK, of `-release` and of the module options against javac's.
 *
 *  The compiler reads the `jrt:` image and `ct.sym` itself and resolves modules with `java.lang.module`, which
 *  is a second implementation of what javac does for the same options. This compares the two for one command line:
 *
 *   - the packages that hold classes, and the classes of each package;
 *   - under `-Yjpms`, the module of each class;
 *   - under `-Yjpms`, the modules that code in the unnamed module reads, and the packages each exports to it.
 *
 *  Options that name files (`--module-path`, `--patch-module`) are not compared.
 */
object JavacOracle {
  private final val MaxPerKind = 20

  /** Since Java 18. Before that, nothing public says which file a module of a javac task was read from. */
  private val getFileObjectOf: Option[Method] =
    try Some(classOf[Elements].getMethod("getFileObjectOf", classOf[Element])) catch { case _: NoSuchMethodException => None }

  def isSupported: Boolean = getFileObjectOf.isDefined

  /** The options that give javac the view of the JDK that the settings give the compiler.
   *
   *  @param allObservable Make every system module a root, as the compiler's class path lists the classes of all of
   *                       them. Otherwise the roots are javac's for code in the unnamed module.
   */
  def javacOptions(settings: Settings, allObservable: Boolean): List[String] =
    settings.releaseValue.filter(_.toInt != Runtime.version().feature()).toList.flatMap(List("--release", _)) :::
      settings.systemPathValue.toList.flatMap(List("--system", _)) :::
      (if (settings.Yjpms.value && settings.limitModules.value.nonEmpty) List("--limit-modules", settings.limitModules.value.mkString(",")) else Nil) :::
      (if (allObservable) List("--add-modules", "ALL-SYSTEM")
       else if (settings.Yjpms.value && settings.addModules.value.nonEmpty) List("--add-modules", settings.addModules.value.mkString(","))
       else Nil)

  /** What a compilation task of javac resolved for a set of its options. */
  final class JavacView(options: List[String]) {
    private val errors = mutable.ListBuffer.empty[String]

    /** What javac had to say about the options. */
    def problems: List[String] = errors.toList

    private val elements: Elements = {
      // A task resolves modules only once it has something to compile.
      val nothing = new SimpleJavaFileObject(URI.create("string:///Nothing.java"), JavaFileObject.Kind.SOURCE) {
        override def getCharContent(ignoreEncodingErrors: Boolean): CharSequence = "class Nothing {}"
      }
      val listener = new DiagnosticListener[JavaFileObject] {
        def report(d: Diagnostic[_ <: JavaFileObject]): Unit = if (d.getKind == Diagnostic.Kind.ERROR) errors += d.getMessage(null)
      }
      try {
        val task = ToolProvider.getSystemJavaCompiler.getTask(null, null, listener, options.asJava, null, Collections.singletonList(nothing)).asInstanceOf[JavacTask]
        task.analyze()
        task.getElements
      } catch {
        case e @ (_: IllegalArgumentException | _: IllegalStateException) =>
          errors += String.valueOf(e.getMessage)
          null
      }
    }

    private val modules: List[ModuleElement] =
      if (elements == null) Nil else elements.getAllModuleElements.asScala.toList.filterNot(_.isUnnamed)

    private val packageElements = mutable.HashMap.empty[String, PackageElement]

    private def enter(module: ModuleElement, name: String): Option[PackageElement] =
      packageElements.get(name).orElse {
        val found = Option(elements.getPackageElement(module, name))
        found.foreach(packageElements(name) = _)
        found
      }

    // All packages of a module are named in its descriptor. That of an older release (`ct.sym`) cannot be read
    // back from javac, and holds little but the exported packages.
    private def descriptorPackages(module: ModuleElement): Iterable[String] =
      try getFileObjectOf.map(_.invoke(elements, module)) match {
        case Some(obj: JavaFileObject) =>
          val in = obj.openInputStream()
          try ModuleDescriptor.read(in).packages.asScala finally in.close()
        case _ => Nil
      } catch {
        // javac throws a NullPointerException for a module of an older release.
        case _: InvocationTargetException | _: IOException | _: InvalidModuleDescriptorException => Nil
      }

    // The description of an older release holds the classes outside its API that classes of the API extend or,
    // being sealed, permit (`jdk.jfr.internal.Control`, `jdk.internal.foreign.AbstractMemorySegmentImpl`), in
    // packages that no module descriptor of that release names. They are found by following those references
    // from every class, and from the classes found that way the signatures of members as well
    // (`jdk.internal.access.foreign.UnmapperProxy`).
    private def enterPackagesOfRelatedClasses(): Unit = {
      val pending = mutable.Queue.empty[(PackageElement, Boolean)]
      packageElements.values.foreach(pkg => pending += ((pkg, false)))
      def visit(tpe: TypeElement, outsideApi: Boolean): Unit = {
        def signature(member: Element): List[TypeMirror] = member match {
          case method: ExecutableElement => method.getReturnType :: method.getParameters.asScala.toList.map(_.asType) ::: method.getThrownTypes.asScala.toList
          case field: VariableElement    => field.asType :: Nil
          case _                         => Nil
        }
        val related = tpe.getSuperclass :: tpe.getInterfaces.asScala.toList ::: tpe.getPermittedSubclasses.asScala.toList :::
          (if (outsideApi) tpe.getEnclosedElements.asScala.toList.flatMap(signature) else Nil)
        related.map { case array: ArrayType => array.getComponentType case other => other }.foreach {
          case declared: DeclaredType =>
            val pkg = elements.getPackageOf(declared.asElement)
            if (pkg != null && !packageElements.contains(pkg.getQualifiedName.toString)) {
              packageElements(pkg.getQualifiedName.toString) = pkg
              pending += ((pkg, true))
            }
          case _ =>
        }
        tpe.getEnclosedElements.asScala.foreach { case nested: TypeElement => visit(nested, outsideApi) case _ => }
      }
      while (pending.nonEmpty) {
        val (pkg, outsideApi) = pending.dequeue()
        pkg.getEnclosedElements.asScala.foreach { case tpe: TypeElement => visit(tpe, outsideApi) case _ => }
      }
    }

    for (module <- modules) {
      module.getDirectives.asScala.foreach {
        case exports: ModuleElement.ExportsDirective => packageElements(exports.getPackage.getQualifiedName.toString) = exports.getPackage
        case opens: ModuleElement.OpensDirective     => packageElements(opens.getPackage.getQualifiedName.toString) = opens.getPackage
        case _                                       =>
      }
      descriptorPackages(module).foreach(enter(module, _))
    }
    if (options.contains("--release")) enterPackagesOfRelatedClasses()

    private val topLevel = mutable.HashMap.empty[String, Map[String, TypeElement]]

    /** The top-level classes that javac finds in a package, by name. */
    def topLevelClasses(pkg: String): Map[String, TypeElement] = topLevel.getOrElseUpdate(pkg, packageElements.get(pkg) match {
      case None          => Map.empty
      case Some(element) => element.getEnclosedElements.asScala.collect { case t: TypeElement => t.getSimpleName.toString -> t }.toMap
    })

    /** The packages in which javac finds classes. */
    def packagesWithClasses: Set[String] = packageElements.keysIterator.filter(topLevelClasses(_).nonEmpty).toSet

    /** The module of a package, or the empty string for a package that javac does not find in a named module. */
    def moduleOf(pkg: String): String = packageElements.get(pkg).flatMap(p => Option(elements.getModuleOf(p))).fold("")(_.getQualifiedName.toString)

    /** Does javac find a member class by its binary name? A `$` separates a nested class from its outer class, or is part of a name. */
    def hasMemberClass(pkg: String, binaryName: String): Boolean = {
      def enclosed(outer: TypeElement, name: String): Option[TypeElement] =
        outer.getEnclosedElements.asScala.collectFirst { case t: TypeElement if t.getSimpleName.contentEquals(name) => t }
      def nested(lookup: String => Option[TypeElement], names: List[String]): Boolean =
        (1 to names.length).exists { n =>
          lookup(names.take(n).mkString("$")).exists { found =>
            val rest = names.drop(n)
            rest.isEmpty || nested(enclosed(found, _), rest)
          }
        }
      nested(topLevelClasses(pkg).get, binaryName.split('$').toList)
    }

    /** The modules that javac observes, with the packages each exports to every module. */
    def exportedPackages: Map[String, Set[String]] = modules.map { module =>
      module.getQualifiedName.toString -> module.getDirectives.asScala.iterator.collect {
        case exports: ModuleElement.ExportsDirective if exports.getTargetModules == null => exports.getPackage.getQualifiedName.toString
      }.toSet
    }.toMap
  }

  def differences(settings: Settings): List[String] = {
    val registry = new CloseableRegistry
    try {
      val own = new PathResolver(settings, registry).result
      val javac = new JavacView(javacOptions(settings, allObservable = true))
      val result = mutable.ListBuffer.empty[String]
      javac.problems.foreach(p => result += s"javac: $p")
      def report(kind: String, items: Iterable[String]): Unit = if (items.nonEmpty) {
        val sorted = items.toList.sorted
        result += s"$kind (${sorted.size}): ${sorted.take(MaxPerKind).mkString(", ")}${if (sorted.size > MaxPerKind) ", ..." else ""}"
      }

      val ownPackages = {
        val found = Set.newBuilder[String]
        def walk(pkg: String): Unit = {
          if (own.classes(PackageName(pkg)).nonEmpty) found += pkg
          own.packages(PackageName(pkg)).foreach(sub => walk(sub.name))
        }
        walk(ClassPath.RootPackage)
        found.result()
      }
      val javacPackages = javac.packagesWithClasses
      report("packages that only the compiler's class path has", ownPackages -- javacPackages)
      report("packages that only javac has", javacPackages -- ownPackages)

      val onlyOwn, onlyJavac, nestedMissing, modules = mutable.ListBuffer.empty[String]
      def qualified(pkg: String, name: String) = if (pkg.isEmpty) name else s"$pkg.$name"
      // javac lists the top-level classes of a package. A nested class is asked for by name; a local or anonymous
      // class, which has a number after a `$`, is not something javac's model has.
      def isMember(name: String) = !name.split('$').drop(1).exists(part => part.isEmpty || part.head.isDigit)
      for (pkg <- ownPackages.intersect(javacPackages)) {
        // A `package-info.class` is not a class of the package.
        val ownClasses = own.classes(PackageName(pkg)).filterNot(_.name == "package-info")
        val ownTop = ownClasses.iterator.map(_.name).filterNot(_.contains('$')).toSet
        val javacTop = javac.topLevelClasses(pkg).keySet.filterNot(_.contains('$'))
        onlyOwn ++= (ownTop -- javacTop).map(qualified(pkg, _))
        onlyJavac ++= (javacTop -- ownTop).map(qualified(pkg, _))
        for (c <- ownClasses if c.name.contains('$') && !javac.topLevelClasses(pkg).contains(c.name) && isMember(c.name) && ownTop(c.name.takeWhile(_ != '$')))
          if (!javac.hasMemberClass(pkg, c.name)) nestedMissing += qualified(pkg, c.name)
        if (settings.Yjpms.value) {
          val javacModule = javac.moduleOf(pkg)
          for (c <- ownClasses if c.jpmsModuleName != javacModule) modules += s"${qualified(pkg, c.name)} (${c.jpmsModuleName} / $javacModule)"
        }
      }
      report("classes that only the compiler's class path has", onlyOwn)
      report("classes that only javac has", onlyJavac)
      report("nested classes that javac does not find", nestedMissing)
      report("classes in a different module (compiler / javac)", modules)

      own match {
        case own: ModulePathClassPath =>
          // What code in the unnamed module reads, and what is exported to it.
          // A module that exports nothing to the unnamed module makes no difference to it, resolved or not.
          def exporting[T](modules: Map[String, T])(size: T => Int) = modules.filter { case (_, packages) => size(packages) > 0 }
          val graph = exporting(own.resolveGraph(None).accessibleModulePackages("").asScala.toMap - ModuleGraphResolver.UNNAMED_MODULE_NAME)(p => if (p eq ResolvedModuleGraph.EXPORT_ALL) 1 else p.size)
          val javacExports = exporting(new JavacView(javacOptions(settings, allObservable = false)).exportedPackages)(_.size)
          report("modules that only the compiler resolves for the unnamed module", graph.keySet -- javacExports.keySet)
          report("modules that only javac resolves for the unnamed module", javacExports.keySet -- graph.keySet)
          val exports = mutable.ListBuffer.empty[String]
          // javac checks `--add-exports` when it resolves a name, and does not add it to the module's directives.
          val added = settings.addExports.value.map(_.takeWhile(_ != '/')).toSet
          for ((module, packages) <- graph if !(packages eq ResolvedModuleGraph.EXPORT_ALL) && !added(module); javacPackages <- javacExports.get(module)) {
            val ownExported = packages.asScala.toSet
            exports ++= (ownExported -- javacPackages).map(p => s"$module/$p (compiler only)")
            exports ++= (javacPackages -- ownExported).map(p => s"$module/$p (javac only)")
          }
          report("packages exported to the unnamed module by only one", exports)
        case _ =>
      }
      result.toList
    } finally registry.close()
  }

  /** Prints the differences for a scalac command line. */
  def main(args: Array[String]): Unit = {
    val settings = new Settings(Console.err.println)
    settings.processArguments(args.toList, processAll = true)
    val found = differences(settings)
    if (found.isEmpty) println("no differences") else found.foreach(println)
    if (found.nonEmpty) sys.exit(1)
  }
}
