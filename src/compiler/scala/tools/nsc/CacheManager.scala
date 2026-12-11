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

import java.nio.file.Path
import scala.reflect.io.{Path => IOPath}


/** Decides how long the compiler's expensive, reusable resources live, and which compilers share them.
 *
 *  The compiler asks for each such resource through `acquire`, and holds the returned lease until
 *  `Global.close`. A build tool can implement this trait, and supply it by overriding `Global.cacheManager`,
 *  to keep resources for the length of a build, to release a JAR just before overwriting it, to skip
 *  validation of inputs it knows to be immutable, or to limit sharing to one build.
 *
 *  The values are internal to one version of the compiler. An implementation stores and closes them
 *  but must not otherwise use them. Keys from different compilers never compare equal, so one
 *  manager can serve several compiler versions.
 *
 *  Implementations must be thread-safe.
 */
trait CacheManager {
  /** A value of the given kind for `key`, derived from the files `inputs`.
   *
   *  Returns a value created earlier for an equal kind, key and inputs if the implementation still
   *  holds one and considers it valid for the current state of `inputs`. Otherwise it calls `create`.
   *
   *  A value must not be closed while a lease on it is open. The implementation may stop handing
   *  out a value at any time.
   *
   *  @param kind   One of the constants of the companion, or a kind added by a later compiler.
   *  @param key    Distinguishes values of one kind derived from the same inputs. Has value equality.
   *  @param inputs The files whose ids identify the value and whose versions tell whether it is still valid,
   *                in an order that is part of its identity. Empty if the user asked for the value to be
   *                reused regardless. Such a value has no file to be invalidated by.
   *  @param create Creates the value. Called at most once.
   */
  def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: Seq[InputFile], create: () => V): CacheManager.Lease[V]

  /** Whether a class path entry may be part of a class loader that is shared between compilers
   *  for as long as its version is unchanged.
   *
   *  By default only JARs are stable, as the contents of a directory can change without its
   *  version changing. A tool that knows more can say so, for example for the class directory of an
   *  upstream project that it will not recompile while compilers that depend on it are open. It is then
   *  responsible for no longer handing out a loader whose entries have changed.
   */
  def isStable(classPathEntry: InputFile): Boolean = classPathEntry.path match {
    case Some(file) => io.Jar.isJarOrZip(file.toFile)
    case None       => IOPath.isExtensionJarOrZip(classPathEntry.id)
  }

  /** The directory of JAR indexes, if the compilers of this manager are to read JARs through them.
   *
   *  An index is a file per JAR that holds its package tree and where each of its files is, so that a JAR's
   *  central directory is read once per machine and not once per JVM. A tool that sets this owns the directory:
   *  it can write the indexes ahead of the build and prune them. `-Yjar-index` takes precedence.
   */
  def jarIndexDirectory: Option[Path] = None

  /** Whether the indexes of `jarIndexDirectory` are kept in one file, as under `-Yjar-index-pack`. */
  def jarIndexPack: Boolean = false
}

object CacheManager {
  /** The contents of a JAR on the class path. */
  final val ClasspathJar = "classpath-jar"
  /** The contents of a JAR on the source path. */
  final val SourcepathJar = "sourcepath-jar"
  /** The classes of the JDK, from its run-time image. */
  final val JrtClasspath = "jrt-classpath"
  /** The classes of an earlier JDK release, from `ct.sym`. */
  final val CtSymClasspath = "ct-sym-classpath"
  /** A class loader for macros. */
  final val MacroClassLoader = "macro-class-loader"
  /** A class loader for compiler plugins. */
  final val PluginClassLoader = "plugin-class-loader"
  /** The modules that the JDK finds in a JAR of the module path. */
  final val ModulePathEntry = "module-path-entry"
  /** The descriptors of the system modules of a `-release` or of a `-system` JDK. */
  final val SystemModules = "system-modules"
  /** The pack of the JAR indexes of a directory, by the directory. */
  final val JarIndexPack = "jar-index-pack"

  /** The open zip file system of a JAR: a `java.nio.file.FileSystem`, under a key that is the `releaseVersion` it was
   *  opened with (`"runtime"` for that of the running JDK). The key and the value are JDK types so that every reader
   *  of JARs in the JVM, javac and compilers in other class loaders included, can lease the one file system.
   */
  final val ZipFileSystem = "zipfs"

  /** One compiler's hold on a value. */
  trait Lease[+V] extends AutoCloseable {
    def value: V

    /** Ends this hold. Does not close the value, which the manager does when it sees fit. Idempotent. */
    def close(): Unit
  }
}
