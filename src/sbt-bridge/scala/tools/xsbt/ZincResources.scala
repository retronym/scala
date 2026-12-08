/*
 * Zinc - The incremental compiler for Scala.
 * Copyright Scala Center, Lightbend dba Akka, and Mark Harrah
 *
 * Scala (https://www.scala-lang.org)
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
 */
package scala.tools
package xsbt

import java.io.InputStream
import java.nio.file.{Files, Path}
import java.util.function.Supplier

import scala.jdk.CollectionConverters._
import scala.tools.nsc.CacheManager

import xsbti.{BasicVirtualFileRef, PathBasedFile, VirtualFile}
import xsbti.compile.CompilerResources

/** Hands the compiler's requests for reusable resources to Zinc, and takes from Zinc what the build tool decides:
 *  which class path entries are stable, and where the indexes of JARs are kept.
 */
private final class ZincResources(resources: CompilerResources) extends CacheManager {
  import ZincResources._

  // The file as Zinc knows it, so that Zinc versions it as it does everywhere else.
  private def asVirtualFile(path: Path): VirtualFile = resources.resolve(path.toString) match {
    case null => new OnDisk(path)
    case file => file
  }

  def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: Seq[Path], create: () => V): CacheManager.Lease[V] = {
    val supplier: Supplier[V] = () => create()
    val lease = resources.acquire[V](kind, key, inputs.map(asVirtualFile).asJava, supplier)
    new CacheManager.Lease[V] {
      def value: V = lease.value()
      def close(): Unit = lease.close()
    }
  }

  override def isStable(classPathEntry: Path): Boolean = resources.isStable(asVirtualFile(classPathEntry))

  override def jarIndexDirectory: Option[Path] = Option(resources.jarIndexDirectory())
}

private object ZincResources {
  /** A file that the compiler found by itself, such as a plugin. */
  private final class OnDisk(path: Path) extends BasicVirtualFileRef(path.toString) with PathBasedFile {
    def contentHash: Long = try Files.getLastModifiedTime(path).toMillis * 31 + Files.size(path) catch { case _: java.io.IOException => 0L }
    def input(): InputStream = Files.newInputStream(path)
    def toPath: Path = path
  }
}
