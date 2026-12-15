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
package transform

import scala.collection.mutable
import scala.tools.nsc.flat._

/**
 * Measurement only: flatten's tree work as edits of flat member tables (`-Yflat-flatten`), with the semantics of
 * `-Yflatten-skip-types`. The symbol-table side stays with flatten's info transformer.
 */
trait FlatFlatten { self: Flatten =>
  import global._

  private object flatTrees extends FlatTrees { val global: self.global.type = self.global }

  private[this] val ownIn = new FlatBuf(1 << 14)
  private[this] var lifts: Lifts = null
  private[this] lazy val window: global.flatWindow.type = global.flatWindow
  private def flatOn = settings.YflatFlatten.value || window.on

  private object flatStats {
    var flatUnits, sharedUnits, fallbackUnits, mismatches = 0
    var flatRows, fallbackRows = 0L
    var exportNs, passNs, unlinkNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
  }

  class FlatPhase(prev: scala.tools.nsc.Phase) extends InfoPhase(prev) with FusedPhase {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      if (flatOn) flatApply(unit, this) else { if (window.on) window.release(unit); newTransformer(unit).transformUnit(unit) }
      flatStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = {
      if (flatOn) lifts = new Lifts({ sym =>
        val t = System.nanoTime
        val s = sym.asInstanceOf[Symbol]
        if (s.sourceModule.isStaticModule) removeSymbolInCurrentScope(s.sourceModule)
        flatStats.unlinkNs += System.nanoTime - t
      })
    }
    def end(): Unit = {
      import flatStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = mutable.ListBuffer(s"flatten phase ${ms(phaseNs)}")
      if (flatOn) {
        lines += (s"flat flatten: $flatUnits units ($flatRows rows, ${lifts.lifted} classes lifted, ${lifts.visited} table entries read, $sharedUnits units unchanged) flat, $fallbackUnits units ($fallbackRows rows) fell back; " +
          s"export ${ms(exportNs)}, table edits ${ms(passNs)}, static-module unlinks ${ms(unlinkNs)}, import ${ms(importNs)}, tree flatten of fallback units ${ms(fallbackNs)}" +
          (if (window.checkOn) s"; tree flatten of the flat units ${ms(treeNs)}; $mismatches mismatches" else ""))
        reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      }
      window.log(lines.toList)
      lifts = null
    }
  }

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    import flatStats._
    var in = ownIn
    val t0 = System.nanoTime
    var form: UnitForm = null
    try {
      if (window.on) {
        form = window.formOf(unit); in = form.buf
        if (form.classesInMembers > 0) throw new Unsupported("class inside a member body")
      } else {
        in.n = 0
        flatTrees.exportTree(unit.body, in)
        if (Members.of(in, 0) == null || in.tag(0) != Tags.PACKAGEDEF) throw new Unsupported("unit is not a package")
        if (flatTrees.classesInMembers > 0) throw new Unsupported("class inside a member body")
      }
      val t1 = System.nanoTime
      exportNs += t1 - t0
      val lifted0 = lifts.lifted; val unlink0 = unlinkNs
      window.census.measure("flatten: table edits and unlinks")(lifts.flattenPackage(in, 0))
      val t2 = System.nanoTime
      passNs += (t2 - t1) - (unlinkNs - unlink0)
      if (lifts.lifted == lifted0) sharedUnits += 1
      val result =
        if (form ne null) { val r = window.finish(unit, form, ph); importNs += System.nanoTime - t2; r }
        else if (lifts.lifted == lifted0) unit.body
        else { val r = flatTrees.importTree(in, 0); importNs += System.nanoTime - t2; r }
      flatUnits += 1; flatRows += in.n
      if (window.checkOn) {
        val t4 = System.nanoTime
        val expected = newTransformer(unit).transform(unit.body)
        treeNs += System.nanoTime - t4
        val d = flatTrees.diff(result, expected)
        if (d != null) { mismatches += 1; reporter.echo(s"flat flatten mismatch in ${unit.source}: $d") }
      }
      if (result ne null) unit.body = result
    } catch {
      case u: Unsupported =>
        fallbackUnits += 1; fallbackRows += in.n; reasons(u.reason) += 1
        val t = System.nanoTime
        if (window.on) window.release(unit)
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
    }
  }
}
