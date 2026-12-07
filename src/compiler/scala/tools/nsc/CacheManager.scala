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

import java.nio.file.{Files, Path}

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
   *  @param inputs The files whose state decides whether the value is still valid, in an order that is
   *                part of its identity. Empty if the user asked for the value to be reused regardless.
   *  @param create Creates the value. Called at most once.
   */
  def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: Seq[Path], create: () => V): CacheManager.Lease[V]

  /** Whether a class path entry may be part of a class loader that is shared between compilers
   *  for as long as its attributes are unchanged.
   *
   *  By default only JAR files are stable, as the contents of a directory can change without its
   *  attributes changing. A tool that knows more can say so, for example for the class directory of an
   *  upstream project that it will not recompile while compilers that depend on it are open. It is then
   *  responsible for no longer handing out a loader whose entries have changed.
   */
  def isStable(classPathEntry: Path): Boolean = {
    val name = classPathEntry.getFileName
    name != null && (name.toString.endsWith(".jar") || name.toString.endsWith(".zip")) && Files.isRegularFile(classPathEntry)
  }

  /** The directory of JAR indexes, if the compilers of this manager are to read JARs through them.
   *
   *  An index is a file per JAR that holds its package tree and where each of its files is, so that a JAR's
   *  central directory is read once per machine and not once per JVM or per javac file manager. A tool that
   *  sets this owns the directory: it can write the indexes ahead of the build and prune them. `-Yjar-index`
   *  takes precedence.
   */
  def jarIndexDirectory: Option[Path] = None
}

object CacheManager {
  /** The contents of a JAR on the class path. */
  final val ClasspathJar = "classpath-jar"
  /** The listing of a class directory that the manager says is stable. */
  final val ClasspathDirectory = "classpath-directory"
  /** A `module-info.java` as javac's parser reads it. */
  final val ModuleDeclaration = "module-declaration"
  /** The contents of a JAR on the source path. */
  final val SourcepathJar = "sourcepath-jar"
  /** The classes of the JDK, from its run-time image. */
  final val JrtClasspath = "jrt-classpath"
  /** The classes of an earlier JDK release, from `ct.sym`. */
  final val CtSymClasspath = "ct-sym-classpath"
  /** The contents of several consecutive class path entries, seen through a `javax.tools.JavaFileManager`. */
  final val ClasspathFileManager = "classpath-file-manager"
  /** The index of a JAR. */
  final val JarIndex = "jar-index"
  /** A class loader for macros. */
  final val MacroClassLoader = "macro-class-loader"
  /** A class loader for compiler plugins. */
  final val PluginClassLoader = "plugin-class-loader"

  /** One compiler's hold on a value. */
  trait Lease[+V] extends AutoCloseable {
    def value: V

    /** Ends this hold. Does not close the value, which the manager does when it sees fit. Idempotent. */
    def close(): Unit
  }
}
