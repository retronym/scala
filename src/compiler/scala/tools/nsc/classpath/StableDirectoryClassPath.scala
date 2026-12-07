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

import java.net.URL
import java.util.concurrent.ConcurrentHashMap

import scala.reflect.io.AbstractFile
import scala.tools.nsc.util.{ClassPath, ClassRepresentation}

/** A class directory that the cache manager vouches for (`CacheManager.isStable`): each package is listed from
 *  disk once, and the listing is shared by every compiler until the manager retires it.
 *
 *  A build tool knows that the class directory of an upstream project does not change while the projects that
 *  depend on it compile, and when it does change. Without that knowledge every compiler lists the directory again.
 */
final class StableDirectoryClassPath(underlying: DirectoryClassPath) extends ClassPath with NoSourcePaths with AutoCloseable {
  private[this] val listings = new ConcurrentHashMap[String, ClassPathEntries]
  private[this] val known = new ConcurrentHashMap[String, java.lang.Boolean]

  private[nsc] def hasPackage(pkg: PackageName): Boolean = known.computeIfAbsent(pkg.dottedString, _ => underlying.hasPackage(pkg))
  private[nsc] def list(inPackage: PackageName): ClassPathEntries = listings.computeIfAbsent(inPackage.dottedString, _ => underlying.list(inPackage))
  private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] = list(inPackage).packages.toVector
  private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = list(inPackage).classesAndSources.iterator.collect { case c: ClassFileEntry => c }.toVector
  override def findClass(className: String): Option[ClassRepresentation] = {
    val (pkg, simpleName) = PackageNameUtils.separatePkgAndClassNames(className)
    list(PackageName(pkg)).classesAndSources.find(_.name == simpleName)
  }
  def findClassFile(className: String): Option[AbstractFile] = findClass(className).flatMap(_.binary)

  def asURLs: Seq[URL] = underlying.asURLs
  def asClassPathStrings: Seq[String] = underlying.asClassPathStrings
  def close(): Unit = ()

  override def toString: String = s"StableDirectoryClassPath(${underlying.dir})"
}
