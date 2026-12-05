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

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.tools.nsc.{CloseableRegistry, Settings}
import scala.tools.nsc.classpath.{JavaFileManagerClassPath, JavacPlatformClassPath, PackageName}
import scala.tools.nsc.util.ClassPath
import scala.tools.util.PathResolver

/** Checks the compiler's own reading of the JDK, of `-release` and of the module options against javac's.
 *
 *  The compiler's own class path reads the `jrt:` image and `ct.sym` directly and resolves modules with
 *  `java.lang.module`, which is a second implementation of what javac does for the same options. This compares
 *  the two for one command line:
 *
 *   - the packages that hold classes, and the classes of each package;
 *   - under `-Yjpms`, the module of each class;
 *   - under `-Yjpms`, the modules that code in the unnamed module reads, and the packages each exports to it.
 */
object JavacOracle {
  private final val MaxPerKind = 20

  def differences(settings: Settings): List[String] = {
    val registry = new CloseableRegistry
    try {
      def classPath(mode: String): ClassPath = {
        // `Settings.copy` leaves out the internal settings, which the module options are.
        val s = new Settings(settings.errorFn)
        s.processArguments(settings.allSettings.valuesIterator.filterNot(_.isDefault).flatMap(_.unparse).toList, processAll = true)
        s.YclasspathFileManager.value = mode
        new PathResolver(s, registry).result
      }
      val own = classPath(JavaFileManagerClassPath.Off)
      val javac = classPath(JavaFileManagerClassPath.All)
      val result = mutable.ListBuffer.empty[String]
      def report(kind: String, items: Iterable[String]): Unit = if (items.nonEmpty) {
        val sorted = items.toList.sorted
        result += s"$kind (${sorted.size}): ${sorted.take(MaxPerKind).mkString(", ")}${if (sorted.size > MaxPerKind) ", ..." else ""}"
      }

      def packagesWithClasses(cp: ClassPath): Set[String] = {
        val found = Set.newBuilder[String]
        def walk(pkg: String): Unit = {
          if (cp.classes(PackageName(pkg)).nonEmpty) found += pkg
          cp.packages(PackageName(pkg)).foreach(sub => walk(sub.name))
        }
        walk(ClassPath.RootPackage)
        found.result()
      }
      val ownPackages = packagesWithClasses(own)
      val javacPackages = packagesWithClasses(javac)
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
        val javacClasses = javac.classes(PackageName(pkg))
        val ownTop = ownClasses.iterator.map(_.name).filterNot(_.contains('$')).toSet
        val javacTop = javacClasses.iterator.map(_.name).filterNot(_.contains('$')).toSet
        onlyOwn ++= (ownTop -- javacTop).map(qualified(pkg, _))
        onlyJavac ++= (javacTop -- ownTop).map(qualified(pkg, _))
        val javacNames = javacClasses.iterator.map(_.name).toSet
        for (c <- ownClasses if c.name.contains('$') && !javacNames(c.name) && isMember(c.name) && ownTop(c.name.takeWhile(_ != '$')))
          if (javac.findClassFile(qualified(pkg, c.name)).isEmpty) nestedMissing += qualified(pkg, c.name)
        if (settings.Yjpms.value) {
          val javacModules = javacClasses.iterator.map(c => c.name -> c.jpmsModuleName).toMap
          for (c <- ownClasses; javacModule <- javacModules.get(c.name) if javacModule != c.jpmsModuleName)
            modules += s"${qualified(pkg, c.name)} (${c.jpmsModuleName} / $javacModule)"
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
          val javacDefault = new JavacPlatformClassPath(JavacPlatformClassPath.options(settings, allObservable = false), None)
          try {
            val javacExports = exporting(javacDefault.exportedPackages)(_.size)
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
          } finally javacDefault.close()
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
