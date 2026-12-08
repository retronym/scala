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
import java.nio.file.Path
import java.util.function.Supplier

import scala.jdk.CollectionConverters._
import scala.tools.nsc.{CacheManager, FileProvider, InputFile}

import xsbti.{BasicVirtualFileRef, PathBasedFile, VirtualFile}
import xsbti.compile.CompilerResources

/** Hands the compiler's requests for files and for reusable resources to Zinc. */
private final class ZincResources(resources: CompilerResources) extends CacheManager with FileProvider {
  import ZincResources._

  def resolve(path: String): InputFile = resources.resolve(path) match {
    case null => null
    case file => new ZincFile(file)
  }

  def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: Seq[InputFile], create: () => V): CacheManager.Lease[V] = {
    val supplier: Supplier[V] = () => create()
    val lease = resources.acquire[V](kind, key, inputs.map(asVirtualFile).asJava, supplier)
    new CacheManager.Lease[V] {
      def value: V = lease.value()
      def close(): Unit = lease.close()
    }
  }

  override def isStable(classPathEntry: InputFile): Boolean = resources.isStable(asVirtualFile(classPathEntry))

  // The build tool decides where the indexes of JARs are kept, so that every compiler of a build shares them.
  override def jarIndexDirectory: Option[Path] = Option(resources.jarIndexDirectory())
  override def jarIndexPack: Boolean = resources.jarIndexPack()
}

private object ZincResources {
  private def asVirtualFile(input: InputFile): VirtualFile = input match {
    case zinc: ZincFile => zinc.file
    case _ =>
      input.path match {
        case Some(path) => new OnDisk(input, path)
        case None       => new Unknown(input)
      }
  }

  /** A file that Zinc told the compiler about. */
  private final class ZincFile(val file: VirtualFile) extends InputFile {
    def id: String = file.id
    // Not consulted, as it is Zinc that validates what it caches.
    def version: AnyRef = java.lang.Long.valueOf(file.contentHash)
    def open(): InputStream = file.input
    override def path: Option[Path] = file match {
      case onDisk: PathBasedFile => Some(onDisk.toPath)
      case _                     => None
    }
  }

  /** A file that the compiler found by itself, such as `ct.sym` or a plugin. */
  private class Unknown(underlying: InputFile) extends BasicVirtualFileRef(underlying.id) with VirtualFile {
    def contentHash: Long = underlying.version.hashCode.toLong
    def input(): InputStream = underlying.open()
  }

  private final class OnDisk(input: InputFile, path: Path) extends Unknown(input) with PathBasedFile {
    def toPath: Path = path
  }
}
