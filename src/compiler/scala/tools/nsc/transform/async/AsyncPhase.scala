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

package scala.tools.nsc.transform.async

import scala.collection.mutable
import scala.reflect.internal.Flags.SYNTHETIC
import scala.tools.nsc.transform.{Transform, TypingTransformers}
import scala.reflect.internal.util.{NoSourceFile, ReplBatchSourceFile, SourceFile}

abstract class AsyncPhase extends Transform with TypingTransformers with AnfTransform with Lifter with LiveVariables {
  self =>
  import global._

  private[async] var currentTransformState: AsyncTransformState = _
  private[async] val asyncNames = new AsyncNames[global.type](global)
  protected[async] val tracing = new Tracing

  val phaseName: String = "async"
  override def enabled: Boolean = settings.async.value

  private final case class AsyncAttachment(awaitSymbol: Symbol, postAnfTransform: Block => Block,
                                           stateDiagram: ((Symbol, Tree) => Option[String => Unit]),
                                           allowExceptionsToPropagate: Boolean) extends PlainAttachment

  /** Marks a method that is passed its state machine as its first parameter, rather than being a member of it.
   *  Recorded before lambdalift, which turns such a local method into a member of the enclosing class. */
  private case object ExternalFsmSelfParam extends PlainAttachment

  // Optimization: avoid the transform altogether if there are no async blocks in a unit.
  private val sourceFilesToTransform = perRunCaches.newSet[SourceFile]()

  private def shouldTransform(unit: CompilationUnit): Boolean =
    // NoSourceFile can happen for, e.g., toolbox compilation; overestimate by always transforming them. See test/async/jvm/toolbox.scala
    unit.source == NoSourceFile || sourceFilesToTransform(unit.source) || (unit.source match {
      // scala/bug#13050, see also `PerRunReporting.repSrc`
      case r: ReplBatchSourceFile => sourceFilesToTransform(r.parserSource)
      case _ => false
    })

  def isNestedAsyncMethod(tree: Tree): Boolean = tree.isInstanceOf[DefDef] && tree.hasAttachment[AsyncAttachment]

  private def asyncBodyOf(dd: DefDef): Tree = (dd.rhs: @unchecked) match {
    case Block(Apply(_, body :: Nil) :: Nil, Literal(Constant(()))) => body
  }

  private def newTransformState(dd: DefDef, attachment: AsyncAttachment, typingTransformer: TypingTransformer): AsyncTransformState = {
    val selfSym = if (dd.hasAttachment[ExternalFsmSelfParam.type]) dd.vparamss.head.head.symbol else NoSymbol
    new AsyncTransformState(
      attachment.awaitSymbol,
      attachment.postAnfTransform,
      attachment.stateDiagram,
      attachment.allowExceptionsToPropagate,
      typingTransformer,
      selfSym,
      dd.vparamss.head.last.symbol,
      asyncBodyOf(dd).tpe,
      asyncNames)
  }

  /** The phase that reports `await` calls that the transform does not support, such as one in a nested method.
   *  It runs before lambdalift, which moves nested methods, classes and functions out of the async block. */
  def newAnalysisPhase(prev: scala.tools.nsc.Phase, phaseName: String): scala.tools.nsc.Phase = new GlobalPhase(prev) {
    def name: String = phaseName
    def apply(unit: CompilationUnit): Unit =
      if (settings.async.value && shouldTransform(unit)) {
        val traverser = new AnalysisTraverser(unit)
        traverser.transform(unit.body)
        traverser.nakedAwaits.foreach(reportNakedAwait)
      }
  }

  private def reportNakedAwait(tree: Tree): Unit = {
    val sym = tree.symbol
    val msg = sym.compileTimeOnlyMessage.getOrElse(s"`${sym.decodedName}` must be enclosed in an `async` block").stripPrefix(compileTimeOnlyPrefix)
    global.reporter.error(tree.pos, msg)
  }

  private final class AnalysisTraverser(unit: CompilationUnit) extends TypingTransformer(unit) {
    val nakedAwaits = mutable.ListBuffer[Tree]()
    private var asyncDepth = 0
    override def transform(tree: Tree): Tree = tree match {
      case dd: DefDef if dd.hasAttachment[AsyncAttachment] =>
        if (dd.symbol.owner.isTerm) dd.updateAttachment(ExternalFsmSelfParam)
        // Inner async blocks first, as the async phase transforms them
        asyncDepth += 1
        try super.transform(tree) finally asyncDepth -= 1
        atOwner(dd, dd.symbol) {
          val saved = currentTransformState
          currentTransformState = newTransformState(dd, dd.attachments.get[AsyncAttachment].get, this)
          try {
            val asyncBody = asyncBodyOf(dd)
            markContainsAwait(asyncBody)
            reportUnsupportedAwaits(asyncBody)
            cleanupContainsAwaitAttachments(asyncBody)
          } finally currentTransformState = saved
        }
        tree
      case rt: RefTree if asyncDepth == 0 && rt.symbol != null && awaits.contains(rt.symbol) =>
        nakedAwaits += rt
        super.transform(tree)
      case _ => super.transform(tree)
    }
  }
  private val awaits: mutable.Set[Symbol] = perRunCaches.newSet[Symbol]()

  /**
   * Mark the given method as requiring an async transform.
   * Refer to documentation in the public API that forwards to this method in src/reflect/scala/reflect/api/Internals.scala
   */
  final def markForAsyncTransform(owner: Symbol, method: DefDef, awaitMethod: Symbol,
                                  config: Map[String, AnyRef]): DefDef = {
    val pos = owner.pos
    if (!settings.async.value)
      reporter.warning(pos, s"${settings.async.name} must be enabled for async transformation.")
    sourceFilesToTransform += pos.source
    val postAnfTransform = config.getOrElse("postAnfTransform", (x: Block) => x).asInstanceOf[Block => Block]
    val stateDiagram = config.getOrElse("stateDiagram", (_: Symbol, _: Tree) => None).asInstanceOf[(Symbol, Tree) => Option[String => Unit]]
    val allowExceptionsToPropagate = config.contains("allowExceptionsToPropagate")
    method.updateAttachment(new AsyncAttachment(awaitMethod, postAnfTransform, stateDiagram, allowExceptionsToPropagate))
    method.updateAttachment(ForceMatchDesugar)
    // Wrap in `{ expr: Any }` to force value class boxing before calling `completeSuccess`, see test/async/run/value-class.scala
    deriveDefDef(method) { rhs =>
      Block(Apply(gen.mkAttributedRef(definitions.Predef_locally), rhs :: Nil).updateAttachment(TypedExpectingUnitAttachment), Literal(Constant(())))
    }.updateAttachment(ChangeOwnerAttachment(owner))
  }

  def newTransformer(unit: CompilationUnit): AstTransformer = new AsyncTransformer(unit)

  private def compileTimeOnlyPrefix: String = "[async] "

  /** Should refchecks defer reporting `@compileTimeOnly` errors for `sym` and instead let this phase issue the warning
   *  if they survive the async tranform? */
  private[scala] def deferCompileTimeOnlyError(sym: Symbol): Boolean = settings.async.value && {
    awaits.contains(sym) || {
      val msg = sym.compileTimeOnlyMessage.getOrElse("")
      val shouldDefer =
        msg.startsWith(compileTimeOnlyPrefix) || (sym.name == nme.await) && msg.contains("must be enclosed") && sym.owner.info.member(nme.async) != NoSymbol
      if (shouldDefer) awaits += sym
      shouldDefer
    }
  }

  // TOOD: figure out how to make the root-level async built-in macro sufficiently configurable:
  //       replace the ExecutionContext implicit arg with an AsyncContext implicit that also specifies the type of the Future/Awaitable/Node/...?
  final class AsyncTransformer(unit: CompilationUnit) extends TypingTransformer(unit) {
    private lazy val liftableMap = new mutable.HashMap[Symbol, (Symbol, List[Tree])]()

    override def transformUnit(unit: CompilationUnit): Unit = {
      if (settings.async.value) {
        if (shouldTransform(unit)) super.transformUnit(unit)
        if (awaits.exists(_.isInitialized)) {
          unit.body.foreach {
            case tree: RefTree if tree.symbol != null && awaits.contains(tree.symbol) => reportNakedAwait(tree)
            case _ =>
          }
        }
      }
    }

    // Together, these transforms below target this tree shaps
    // {
    //    class $STATE_MACHINE extends ... {
    //      def $APPLY_METHOD(....) = {
    //      ...
    //      }.updateAttachment(AsyncAttachment(...))
    //    }
    // }
    //
    // The RHS of the method is transformed into a state machine with that transformation tailored by the
    // `AsyncAttachment` (the await method, the post-ANF hook and so on). Local val/var/def/class/object trees that are referred to from multiple states
    // are lifted into members of the enclosing class.
    override def transform(tree: Tree): Tree =
      super.transform(tree) match {
        case cd: ClassDef if liftableMap.contains(cd.symbol) =>
          val (applySym, liftedTrees) = liftableMap.remove(cd.symbol).get
          val liftedSyms = liftedTrees.iterator.map(_.symbol).toSet
          val cd1 = atOwner(cd.symbol) {
            deriveClassDef(cd)(impl => {
              deriveTemplate(impl)(liftedTrees ::: _)
            })
          }
          assert(localTyper.context.owner == cd.symbol.owner, "local typer context's owner must be ClassDef symbol's owner")
          val withFields = new UseFields(localTyper, cd.symbol, applySym, liftedSyms, NoSymbol).transform(cd1)
          withFields

        case dd: DefDef if dd.hasAttachment[AsyncAttachment] =>
          val asyncAttachment = dd.getAndRemoveAttachment[AsyncAttachment].get
          val asyncBody = asyncBodyOf(dd)

          atOwner(dd, dd.symbol) {
            val saved = currentTransformState
            currentTransformState = newTransformState(dd, asyncAttachment, this)
            val selfSym = currentTransformState.exteralFsmSelfParam
            try {
              val (newRhs, liftedTrees) = asyncTransform(asyncBody)
              liftableMap(currentTransformState.stateMachineClass) = (dd.symbol, liftedTrees)
              val liftedSyms = liftedTrees.iterator.map(_.symbol).toSet
              val withFields = new UseFields(localTyper, currentTransformState.stateMachineClass, dd.symbol, liftedSyms, selfSym).transform(newRhs)
              deriveDefDef(dd)(_ => withFields)
            } finally {
              currentTransformState = saved
            }
          }
        case transformed => transformed
      }

    private def asyncTransform(asyncBody: Tree): (Tree, List[Tree]) = {
      val transformState = currentTransformState
      import transformState.applySym

      val asyncPos = asyncBody.pos

      // We mark whether each sub-tree of `asyncBody` that do or do not contain an await in thus pre-processing pass.
      // The ANF transform can then efficiently query this to selectively transform the tree.
      markContainsAwait(asyncBody)

      // Transform to A-normal form:
      //  - no await calls in qualifiers or arguments,
      //  - if/match only used in statement position.
      val anfTree: Block = transformState.postAnfTransform(new AnfTransformer(localTyper).apply(asyncBody))

      // The ANF transform re-parents some trees, so the previous traversal to mark ancestors of
      // await is no longer reliable. Clear previous results and run it again for use in the `buildAsyncBlock`.
      cleanupContainsAwaitAttachments(anfTree)
      markContainsAwait(anfTree)

      val asyncBlock = buildAsyncBlock(anfTree)

      val liftedFields: List[Tree] = liftables(asyncBlock.asyncStates)

      // Null out lifted fields become unreachable at each state.
      val nullOut = true
      if (nullOut) {
        for ((state, (preNulls, postNulls)) <- fieldsToNullOut(asyncBlock.asyncStates, asyncBlock.asyncStates.last, liftedFields)) {
          val asyncState = asyncBlock.asyncStates.find(_.state == state).get
          if (asyncState.hasNonTerminalNextState)
            asyncState.insertNullAssignments(preNulls.iterator, postNulls.iterator)
        }
      }

      // Assemble the body of the apply method, which is dispactches on the current state id.
      val applyBody = atPos(asyncPos)(asyncBlock.onCompleteHandler)

      // Logging
      if ((settings.isDebug && shouldLogAtThisPhase))
        logDiagnostics(anfTree, asyncBlock, asyncBlock.asyncStates.map(_.toString))
      // Offer async frontends a change to produce the .dot diagram
      transformState.dotDiagram(applySym, asyncBody).foreach(f => f(asyncBlock.toDot))

      cleanupContainsAwaitAttachments(applyBody)

      (applyBody, liftedFields)
    }

    // Adjust the tree to:
    //   - lifted local variables are entered into the scope of the state machine class
    //   - references to them are rewritten as referencs to the fields.
    //   - the rhs of ValDefs that initialize such fields is turned into an assignment to the field
    //   - a function reads the fields it refers to when it is created
    private class UseFields(initLocalTyper: analyzer.Typer, stateMachineClass: Symbol,
                            applySym: Symbol, liftedSyms: Set[Symbol], selfSym: Symbol) extends explicitOuter.OuterPathTransformer(initLocalTyper) {
      private def fieldSel(tree: Tree) = {
        assert(currentOwner != NoSymbol, "currentOwner cannot be NoSymbol")
        val outerOrThis =
          if (selfSym != NoSymbol)
            gen.mkAttributedIdent(selfSym)
          else if (stateMachineClass == currentClass)
            gen.mkAttributedThis(stateMachineClass)
          else {
            // These references need to be selected from an outer reference, because explicitouter
            // has already run we must perform this transform explicitly here.
            tree.symbol.makeNotPrivate(tree.symbol.owner)
            outerPath(outerValue, currentClass.outerClass, stateMachineClass)
          }
        atPos(tree.pos)(Select(outerOrThis.setType(stateMachineClass.tpe), tree.symbol).setType(tree.symbol.tpe))
      }
      override def transform(tree: Tree): Tree = tree match {
        case ValDef(_, _, _, rhs) if liftedSyms(tree.symbol) && currentOwner == applySym =>
          // Drop the lifted definitions from the apply method
          val rhs1 = transform(rhs.changeOwner(tree.symbol, currentOwner))
          deriveTree(rhs1, definitions.UnitTpe)(t => treeCopy.Assign(rhs1, fieldSel(tree), adapt(t, tree.symbol.tpe)))
        case _: DefTree if liftedSyms(tree.symbol) && currentOwner == applySym =>
          // Drop the lifted definitions from the apply method
          EmptyTree
        case md: MemberDef =>
          if (currentOwner == stateMachineClass) {
            if (liftedSyms(tree.symbol)) {
              stateMachineClass.info.decls.enter(md.symbol)
              super.transform(tree)
            } else if (md.symbol == applySym || md.symbol == stateMachineClass) {
              super.transform(tree)
            } else tree
          } else super.transform(tree)
        case Assign(i @ Ident(name), rhs) if liftedSyms(i.symbol) =>
          treeCopy.Assign(tree, fieldSel(i), adapt(transform(rhs), i.symbol.tpe))
        case Ident(name) if liftedSyms(tree.symbol) =>
          fieldSel(tree).setType(tree.tpe)
        case fn: Function =>
          // lambdalift has made the function body a call to a method, passing the locals that the function refers to,
          // which delambdafy captures when it creates the function. A local in the body of a loop is a new variable in
          // each iteration, but all iterations share the field that it is lifted to, so read the field when the
          // function is created rather than when it is called. A var that a function refers to is a box by now, so
          // the function still shares the variable with the rest of its iteration.
          val captured = fn.body.collect { case i: Ident if liftedSyms(i.symbol) => i.symbol }.distinct
          if (captured.isEmpty) super.transform(tree)
          else {
            val copies = captured.map { sym =>
              val copy = currentOwner.newTermSymbol(unit.freshTermName(sym.name.toStringWithSuffix("$")), tree.pos, SYNTHETIC).setInfo(sym.info)
              atPos(tree.pos)(ValDef(copy, fieldSel(Ident(sym).setPos(tree.pos))).setType(NoType))
            }
            val fn1 = super.transform(tree.substituteSymbols(captured, copies.map(_.symbol)))
            atPos(tree.pos)(Block(copies, fn1).setType(fn1.tpe))
          }
        case _: TypeTree =>
          tree
        case _ =>
          super.transform(tree)
      }

      // Use localTyper to adapt () to BoxedUnit in `val ifRes: Object; if (cond) "" else ()`
      private def adapt(tree: Tree, pt: Type): Tree = localTyper.typed(tree, pt)
    }

    private def logDiagnostics(anfTree: Tree, block: AsyncBlock, states: Seq[String]): Unit = {
      val pos = currentTransformState.applySym.pos
      val location = try pos.source.path catch { case _: UnsupportedOperationException => pos.toString }
      inform(s"In file '$location':")
      inform(s"ANF transform expands to:\n $anfTree")
      states foreach (s => inform(s))
      inform("===== DOT =====")
      inform(block.toDot)
    }
  }
}
