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

package scala.tools.nsc
package plugins

import java.net.URL
import java.util

import scala.reflect.internal.util.ScalaClassLoader
import scala.reflect.io.Path
import scala.tools.nsc.Reporting.WarningCategory
import scala.reflect.io.AbstractFile
import scala.tools.nsc.classpath.{CacheKey, InMemoryArchive}
import scala.tools.nsc.util.ClassPath
import scala.tools.util.PathResolver.Defaults

/** Support for run-time loading of compiler plugins.
 */
trait Plugins { global: Global =>

  /** Load a rough list of the plugins.  For speed, it
   *  does not instantiate a compiler run.  Therefore it cannot
   *  test for same-named phases or other problems that are
   *  filtered from the final list of plugins.
   */
  protected def loadRoughPluginsList(): List[Plugin] = {
    def asPath(p: String) = ClassPath split p
    val paths  = settings.plugin.value filter (_ != "") map (s => asPath(s) map Path.apply)
    val dirs   = {
      def injectDefault(s: String) = if (s.isEmpty) Defaults.scalaPluginPath else s
      asPath(settings.pluginsDir.value) map injectDefault map Path.apply
    }
    val maybes = Plugin.loadAllFrom(paths, dirs, settings.disable.value, findPluginClassLoader(_))
    val (goods, errors) = maybes partition (_.isSuccess)
    // Explicit parameterization of recover to avoid -Xlint warning about inferred Any
    errors foreach (_.recover[Any] {
      // legacy behavior ignores altogether, so at least warn devs
      case e: MissingPluginException => if (global.isDeveloper) runReporting.warning(NoPosition, e.getMessage, WarningCategory.OtherDebug, site = "")
      case e: Exception              => inform(e.getMessage)
    })
    val classes = goods map (_.get)  // flatten

    // Each plugin must only be instantiated once. A common pattern
    // is to register annotation checkers during object construction, so
    // creating multiple plugin instances will leave behind stale checkers.
    classes map (Plugin.instantiate(_, this))
  }

  /**
    * Locate or create the classloader to load a compiler plugin with `classpath`.
    *
    * Subclasses may override to customise the behaviour. The returned classloader must return the first
    * from plugin descriptor from `classpath` when `getResource("scalac-plugin.xml")` is called.
    *
    * @param classpath
    * @return
    */
  protected def findPluginClassLoader(classpath: Seq[Path]): ClassLoader = {
    def newLoader = () => {
      val compilerLoader = classOf[Plugin].getClassLoader
      val urls = classpath map pluginURL
      new ScalaClassLoader.URLClassLoader(urls, compilerLoader) {
        // scala/bug#11666 no parent delegation for plugin.xml to avoid getting plugin.xml from parent classloader

        override def getResources(name: String): util.Enumeration[URL] = {
          if (name == Plugin.PluginXML) findResources(name);
          else super.getResources(name)
        }

        override def getResource(name: String): URL = {
          if (name == Plugin.PluginXML) findResource(name);
          else super.getResource(name)
        }
      }
    }

    cachedClassLoader(CacheManager.PluginClassLoader, classOf[Plugin].getClassLoader, classpath.map(pluginURL), settings.YcachePluginClassLoader.value, closeableRegistry)(newLoader)
  }

  // Where a class loader reads an entry of `-Xplugin`, which may be a JAR that the build tool holds in memory.
  private def pluginURL(entry: Path): URL = settings.pathFactory match {
    case _: FileProviderPathFactory =>
      settings.pathFactory.getDirectory(entry.path) match {
        case archive: InMemoryArchive => archive.classLoaderURL
        case _                        => entry.toURL
      }
    case _ => entry.toURL
  }

  /**
   * The classloader for `classpath`, obtained from the `CacheManager` as the given kind if `policy` allows,
   * which by default shares it with other compilers.
   *
   * Sharing avoids repeating the classloading, static initialization and JIT warmup of
   * plugins and macros in each compiler, as measured in https://github.com/scala/scala-dev/issues/458.
   */
  private def cachedClassLoader[L <: ClassLoader with AutoCloseable](kind: String, parent: ClassLoader, classpath: Seq[URL], policy: String, registry: CloseableRegistry,
                                onUncacheable: String => Unit = _ => ())
                               (newLoader: () => L): L = {
    def uncached(reason: String) = {
      onUncacheable(reason)
      val loader = newLoader()
      registry.registerCloseable(loader)
      loader
    }
    // The file behind each entry: a JAR that the build tool holds in memory, or a file on disk.
    lazy val files: Seq[(URL, Option[InputFile])] = classpath.filterNot(_.getProtocol == "jrt").map { url =>
      url -> InMemoryArchive.ofClassLoaderURL(url).map(_.inputFile).orElse {
        // Null or an exception for a URL that is not of a file, as is that of a virtual directory.
        (try AbstractFile.getURL(url) catch { case _: IllegalArgumentException => null }) match {
          case null                      => None
          case file if file.file == null => None
          case file                      => Some(new DiskFile(file.file.toPath))
        }
      }
    }
    lazy val paths = files.map(_._2.get)
    if (policy == settings.CachePolicy.None.name) uncached("caching is disabled due to a policy setting")
    else if (files.exists(_._2.isEmpty))
      uncached(s"caching is disabled because of the following classpath elements: ${files.collect { case (url, None) => url }.mkString(", ")}.")
    else if (policy == settings.CachePolicy.Always.name)
      // The user asked for the loader to be reused whatever happens to its files, so none is an input to validate.
      registry.acquire(kind, CacheKey((parent, paths.map(_.id))), Nil)(newLoader())
    else {
      val unstable = files.zip(paths).collect { case ((url, _), path) if !cacheManager.isStable(path) => url }
      if (unstable.nonEmpty) uncached(s"caching is disabled because of the following classpath elements: ${unstable.mkString(", ")}.")
      else registry.acquire(kind, CacheKey(parent), paths)(newLoader())
    }
  }

  protected lazy val roughPluginsList: List[Plugin] = loadRoughPluginsList()

  /** Load all available plugins.  Skips plugins that
   *  either have the same name as another one, or which
   *  define a phase name that another one does.
   */
  protected def loadPlugins(): List[Plugin] = {
    // remove any with conflicting names or subcomponent names
    def pick(plugins: List[Plugin], plugNames: Set[String], phaseNames: Set[String]): List[Plugin] = plugins match {
      case Nil          => Nil // early return
      case plug :: tail =>
        val plugPhaseNames    = Set(plug.components map (_.phaseName): _*)
        def withoutPlug       = pick(tail, plugNames, plugPhaseNames)
        def withPlug          = plug :: pick(tail, plugNames + plug.name, phaseNames ++ plugPhaseNames)
        lazy val commonPhases = phaseNames intersect plugPhaseNames

        def note(msg: String): Unit = if (settings.verbose.value) inform(msg format plug.name)
        def fail(msg: String)       = { note(msg) ; withoutPlug }

        if (plugNames contains plug.name)
          fail("[skipping a repeated plugin: %s]")
        else if (settings.disable.value contains plug.name)
          fail("[disabling plugin: %s]")
        else if (!commonPhases.isEmpty)
          fail("[skipping plugin %s because it repeats phase names: " + (commonPhases mkString ", ") + "]")
        else {
          note("[loaded plugin %s]")
          withPlug
        }
    }

    val plugs = pick(roughPluginsList, Set(), (phasesSet map (_.phaseName)).toSet)

    // Verify required plugins are present.
    for (req <- settings.require.value ; if !(plugs exists (_.name == req)))
      globalError("Missing required plugin: " + req)

    // Verify no non-existent plugin given with -P
    for {
      opt <- settings.pluginOptions.value
      if !(plugs exists (opt startsWith _.name + ":"))
    } globalError("bad option: -P:" + opt)

    // Plugins may opt out, unless we just want to show info
    plugs filter (p => p.init(p.options, globalError) || (settings.isDebug && settings.isInfo))
  }

  lazy val plugins: List[Plugin] = loadPlugins()

  /** A description of all the plugins that are loaded */
  def pluginDescriptions: String =
    roughPluginsList map (x => "%s - %s".format(x.name, x.description)) mkString "\n"

  /**
   * Extract all phases supplied by plugins and add them to the phasesSet.
   * @see phasesSet
   */
  protected def computePluginPhases(): Unit =
    for (p <- plugins; c <- p.components) addToPhasesSet(c, c.description)

  /** Summary of the options for all loaded plugins */
  def pluginOptionsHelp: String =
    (for (plug <- roughPluginsList ; help <- plug.optionsHelp) yield {
      "\nOptions for plugin '%s':\n%s\n".format(plug.name, help)
    }).mkString

  /** The parent of the macro class loader, which is where a macro finds the compiler and any class of the tool
    * that embeds it. Compilers share a cached macro class loader only if they name the same parent. A tool that
    * defines its subclass of `Global` in a new class loader for each compile, and has no class that a macro needs,
    * should name a loader that outlives those, or no macro class loader is shared.
    */
  protected def macroClassLoaderParent: ClassLoader = getClass.getClassLoader

  /** Obtains a `ClassLoader` instance used for macro expansion.
    *
    *  By default a new `ScalaClassLoader` is created using the classpath
    *  from global and the classloader of self as parent.
    *
    *  Mirrors with runtime definitions (e.g. Repl) need to adjust this method.
    */
  def findMacroClassLoader(): ClassLoader = {
    val classpath: Seq[URL] = if (settings.YmacroClasspath.isSetByUser) {
      for {
        file <- ClassPath.expandPath(settings.YmacroClasspath.value, expandStar = true)
        af <- Option(settings.pathFactory.getDirectory(file))
      } yield af match {
        case archive: InMemoryArchive => archive.classLoaderURL
        case _                        => af.file.toURI.toURL
      }
    } else global.classPath.asURLs
    val parent = macroClassLoaderParent
    // Where the class path is read through JAR indexes, so are the classes of macros: a `URLClassLoader` opens
    // every JAR that precedes the one with the class it is asked for.
    def indexedEntries: Option[Array[AnyRef]] =
      if (settings.YmacroClasspath.isSetByUser) None
      else {
        def flatten(cp: ClassPath): Seq[ClassPath] = cp match {
          case scala.tools.nsc.classpath.AggregateClassPath(entries) => entries.flatMap(flatten)
          case entry                                                 => entry :: Nil
        }
        val entries = flatten(global.classPath)
        if (!entries.exists(_.isInstanceOf[scala.tools.nsc.classpath.JarIndexClassPath])) None
        else Some(entries.iterator.flatMap {
          case indexed: scala.tools.nsc.classpath.JarIndexClassPath => indexed.indexForClassLoader match {
            case Some(index) => index :: Nil
            case None        => indexed.asURLs
          }
          case entry                                                => entry.asURLs.filterNot(_.getProtocol == "jrt")
        }.toArray[AnyRef])
      }
    def newLoader: () => ClassLoader with java.io.Closeable = () => {
      analyzer.macroLogVerbose("macro classloader: initializing from -cp: %s".format(classpath))
      indexedEntries match {
        case Some(entries) => new scala.tools.nsc.classpath.IndexedClassLoader(entries, parent)
        case None          => ScalaClassLoader.fromURLs(classpath, parent)
      }
    }

    // A loader is asked for in each run, and held until the end of that run.
    val heldForThisRun = new CloseableRegistry(cacheManager)
    perRunCaches.recordCloseable(heldForThisRun)
    cachedClassLoader(CacheManager.MacroClassLoader, parent, classpath, settings.YcacheMacroClassLoader.value, heldForThisRun,
      onUncacheable = msg => analyzer.macroLogVerbose(s"macro classloader: $msg."))(newLoader)
  }
}
