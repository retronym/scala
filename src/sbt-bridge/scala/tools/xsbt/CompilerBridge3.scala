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

import scala.tools.nsc.FileProviderPathFactory

import xsbti.{AnalysisCallback, Logger, Reporter, VirtualFile}
import xsbti.compile._

/** The bridge for a Zinc that manages the compiler's resources.
 *
 *  Apart from `CompilerBridge` so that an older Zinc, which lacks `CompilerInterface3`, never links this class.
 */
final class CompilerBridge3 extends CompilerInterface3 {
  override def run(
      sources: Array[VirtualFile],
      changes: DependencyChanges,
      options: Array[String],
      output: Output,
      callback: AnalysisCallback,
      delegate: Reporter,
      progress: CompileProgress,
      log: Logger
  ): Unit = new CompilerBridge().run(sources, changes, options, output, callback, delegate, progress, log)

  override def run(
      sources: Array[VirtualFile],
      changes: DependencyChanges,
      options: Array[String],
      output: Output,
      callback: AnalysisCallback,
      delegate: Reporter,
      progress: CompileProgress,
      log: Logger,
      resources: CompilerResources
  ): Unit = {
    val zinc = new ZincResources(resources)
    CompilerBridge.run(sources, changes, options, output, callback, delegate, progress, log, zinc, new FileProviderPathFactory(zinc))
  }
}
