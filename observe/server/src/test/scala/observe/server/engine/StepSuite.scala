// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.engine

import cats.data.NonEmptyList
import cats.effect.Deferred
import cats.effect.IO
import cats.effect.Ref
import cats.effect.testkit.TestControl
import cats.implicits.*
import fs2.Stream
import lucuma.core.enums.Instrument.GmosSouth
import lucuma.core.enums.SequenceType
import munit.CatsEffectSuite
import observe.common.test.*
import observe.model.ActionType
import observe.model.SequenceStatus
import observe.model.SequenceStatus.*
import observe.model.SequenceStatus.IsSequenceHoldRequested
import observe.model.StepState
import observe.model.enums.ObservatorySubsystem
import observe.server.EngineState
import observe.server.SeqEvent
import observe.server.SequenceData
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import org.typelevel.otel4s.trace.Tracer

import scala.Function.const
import scala.concurrent.duration.*

class StepSuite extends CatsEffectSuite {

  private given L: Logger[IO] = Slf4jLogger.getLoggerFromName[IO]("observe")
  private given Tracer[IO]    = Tracer.noop[IO]

  private val obsId = observationId(1)

  private val executionEngine =
    Engine.build[IO]((eng, obsId, _, _) => eng.startLoadedStep(obsId).as(SeqEvent.NullSeqEvent))

  private object DummyResult extends Result.RetVal with Serializable
  private val result                      = Result.OK(DummyResult)
  private val failure                     = Result.Error("Dummy error")
  private val actionFailed                = fromF[IO](ActionType.Undefined, IO(failure))
    .copy(state = Action.State(Action.ActionState.Failed(failure), Nil))
  private val action: Action[IO]          = fromF[IO](ActionType.Undefined, IO(result))
  private val actionCompleted: Action[IO] =
    action.copy(state = Action.State(Action.ActionState.Completed(DummyResult), Nil))

  def simpleStep(
    pending: List[ParallelActions[IO]],
    focus:   Execution[IO],
    done:    List[NonEmptyList[Result]]
  ): ExecutionZipper[IO] = {
    val rollback: (Execution[IO], List[ParallelActions[IO]]) = {
      val doneParallelActions: List[ParallelActions[IO]]  = done.map(_.map(const(action)))
      val focusParallelActions: List[ParallelActions[IO]] = focus.toParallelActionsList
      doneParallelActions ++ focusParallelActions ++ pending match {
        case Nil     => (Execution.empty, Nil)
        case x :: xs => (Execution(x.toList), xs)
      }
    }

    ExecutionZipper(
      id = stepId(1),
      pending = pending,
      focus = focus,
      done = done.map(_.map { r =>
        val x = fromF[IO](ActionType.Observe, IO(r))
        x.copy(state = Execution.actionStateFromResult(r)(x.state))
      }),
      rolledback = rollback
    )
  }

  val stepz0: ExecutionZipper[IO]         = simpleStep(Nil, Execution.empty, Nil)
  val stepza0: ExecutionZipper[IO]        =
    simpleStep(List(NonEmptyList.one(action)), Execution.empty, Nil)
  val stepza1: ExecutionZipper[IO]        =
    simpleStep(List(NonEmptyList.one(action)), Execution(List(actionCompleted)), Nil)
  val stepzr0: ExecutionZipper[IO]        =
    simpleStep(Nil, Execution.empty, List(NonEmptyList.one(result)))
  val stepzr1: ExecutionZipper[IO]        =
    simpleStep(Nil, Execution(List(actionCompleted, actionCompleted)), Nil)
  val stepzr2: ExecutionZipper[IO]        = simpleStep(
    Nil,
    Execution(List(actionCompleted, actionCompleted)),
    List(NonEmptyList.one(result))
  )
  val stepzar0: ExecutionZipper[IO]       =
    simpleStep(Nil, Execution(List(actionCompleted, action)), Nil)
  val stepzar1: ExecutionZipper[IO]       = simpleStep(
    List(NonEmptyList.one(action)),
    Execution(List(actionCompleted, actionCompleted)),
    List(NonEmptyList.one(result))
  )
  private def startEvent(eng: Engine[IO]) =
    Event.modifyState(eng.startLoadedStep(obsId).as(SeqEvent.NullSeqEvent))

  /**
   * Emulates TCS configuration in the real world.
   */
  val configureTcs: Action[IO] = fromF[IO](
    ActionType.Configure(ObservatorySubsystem.Tcs),
    for {
      _ <- L.info("System: Start TCS configuration")
      _ <- IO.sleep(new FiniteDuration(200, MILLISECONDS))
      _ <- L.info("System: Complete TCS configuration")
    } yield Result.OK(DummyResult)
  )

  /**
   * Emulates Instrument configuration in the real world.
   */
  val configureInst: Action[IO] = fromF[IO](
    ActionType.Configure(GmosSouth),
    for {
      _ <- L.info("System: Start Instrument configuration")
      _ <- IO.sleep(new FiniteDuration(150, MILLISECONDS))
      _ <- L.info("System: Complete Instrument configuration")
    } yield Result.OK(DummyResult)
  )

  /**
   * Emulates an observation in the real world.
   */
  val observe: Action[IO] = fromF[IO](
    ActionType.Observe,
    for {
      _ <- L.info("System: Start observation")
      _ <- IO.sleep(new FiniteDuration(200, MILLISECONDS))
      _ <- L.info("System: Complete observation")
    } yield Result.OK(DummyResult)
  )

  def error(errMsg: String): Action[IO] = fromF[IO](
    ActionType.Undefined,
    IO.sleep(new FiniteDuration(200, MILLISECONDS)) *>
      Result.Error(errMsg).pure[IO]
  )

  def aborted: Action[IO] = fromF[IO](ActionType.Undefined,
                                      IO.sleep(new FiniteDuration(200, MILLISECONDS)) *>
                                        Result.OKAborted(DummyResult).pure[IO]
  )

  def errorSet1(errMsg: String): (Ref[IO, Int], Action[IO]) = {
    val ref    = Ref.unsafe[IO, Int](0)
    val action = fromF[IO](ActionType.Undefined,
                           ref.update(_ + 1).as(Result.OK(DummyResult)),
                           Result.Error(errMsg).pure[IO],
                           ref.update(_ + 1).as(Result.OK(DummyResult))
    )
    (ref, action)
  }

  def errorSet2(errMsg: String): Action[IO] =
    fromF[IO](ActionType.Undefined, Result.Error(errMsg).pure[IO])

  def fatalError(errMsg: String): Action[IO] =
    fromF[IO](ActionType.Undefined, IO.raiseError(new RuntimeException(errMsg)))

  def triggerPause(eng: Engine[IO]): Action[IO] = fromF[IO](
    ActionType.Undefined,
    for {
      _ <- eng.offer(Event.requestSequenceHold(obsId, user))
      // There is not a distinct result for Pause because the Pause action is a
      // trick for testing but we don't need to support it in real life, the pause
      // input event is enough.
    } yield Result.OK(DummyResult)
  )

  def triggerStart(eng: Engine[IO]): Action[IO] = fromF[IO](
    ActionType.Undefined,
    for {
      _ <- eng.offer(Event.modifyState(eng.startLoadedStep(obsId).as(SeqEvent.NullSeqEvent)))
      // Same case that the pause action
    } yield Result.OK(DummyResult)
  )

  // Simulates a Rewind request (UI "Rewind" button) arriving while a config action is running:
  // same trick as `triggerPause`, an action that offers the event as a side effect of its `gen`.
  def triggerRewindRequest(eng: Engine[IO]): Action[IO] = fromF[IO](
    ActionType.Undefined,
    eng.offer(Event.requestStepRewind(obsId, user)).as(Result.OK(DummyResult))
  )

  def triggerRewindRequestAndCancel(eng: Engine[IO]): Action[IO] = fromF[IO](
    ActionType.Undefined,
    (eng.offer(Event.requestStepRewind(obsId, user)) >>
      eng.offer(Event.cancelStepRewindRequest(obsId, user))).as(Result.OK(DummyResult))
  )

  // A stop-owned interrupt (as stop/abort/pause-exposure raise it) followed by a rewind cancel.
  def triggerStopAndCancelRewind(eng: Engine[IO]): Action[IO] = fromF[IO](
    ActionType.Undefined,
    (eng.offer(Event.actionStop(obsId, _ => Stream.empty)) >>
      eng.offer(Event.cancelStepRewindRequest(obsId, user))).as(Result.OK(DummyResult))
  )

  def triggerStopBeforeObserve(eng: Engine[IO]): Action[IO] = fromF[IO](
    ActionType.Undefined,
    for {
      _ <- eng.offer(Event.actionStop(obsId, _ => Stream.empty))
    } yield Result.OK(DummyResult)
  )

  // Simulates `stepInterruptRequested` being set while the exposure itself is already running (e.g. a
  // stop/abort/pause of the exposure), as opposed to a Rewind request made while configuring.
  // The action waits for the engine to handle the stop before completing: they race otherwise.
  def observeSettingStepInterruptRequested(eng: Engine[IO]): Action[IO] = fromF[IO](
    ActionType.Observe,
    for {
      handled <- Deferred[IO, Unit]
      _       <- eng.offer(Event.actionStop(obsId, _ => Stream.exec(handled.complete(()).void)))
      _       <- handled.get
    } yield Result.OK(DummyResult)
  )

  def isFinished(status: SequenceStatus): Boolean = status match {
    case SequenceStatus.Idle      => true
    case SequenceStatus.Completed => true
    case SequenceStatus.Failed(_) => true
    case SequenceStatus.Aborted   => true
    case _                        => false
  }

  private def runToCompletionIO(s0: EngineState[IO]) =
    for {
      eng <- executionEngine
      _   <- eng.offer(Event.modifyState(eng.startLoadedStep(obsId).as(SeqEvent.NullSeqEvent)))
    } yield eng
      .process(PartialFunction.empty)(s0)
      .drop(1)
      .takeThrough(a => !isFinished(a._2.sequences(obsId).seq.status))
      .map(_._2)
      .compile

  def runToCompletionLastIO(s0: EngineState[IO]): IO[Option[EngineState[IO]]] =
    runToCompletionIO(s0).flatMap(_.last)

  def runToCompletionAllIO(s0: EngineState[IO]): IO[List[EngineState[IO]]] =
    runToCompletionIO(s0).flatMap(_.toList)

  // This test must have a simple step definition and the known sequence of updates that running that step creates.
  // The test will just run step and compare the output with the predefined sequence of updates.

  // The difficult part is to set the pause command to interrupts the step execution in the middle.
  test(
    "pause should stop execution in response to a pause command, after current step completes"
  ) {
    def qs0(eng: Engine[IO]): EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.of(configureTcs, configureInst, triggerPause(eng)), // Execution
              NonEmptyList.one(observe)                                        // Execution
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    def notFinished(v: (EventResult, EngineState[IO])): Boolean =
      !isFinished(v._2.sequences(obsId).seq.status)

    val m: fs2.Stream[IO, SequenceData[IO]] =
      for {
        eng <- Stream.eval(executionEngine)
        _   <- Stream.eval(eng.offer(startEvent(eng)))
        u   <- eng
                 .process(PartialFunction.empty)(qs0(eng))
                 .drop(1)
                 .takeThrough(notFinished)
                 .map(_._2)
      } yield u.sequences(obsId)

    m.compile.last
      .map: l =>
        l.map(_.seq)
          .exists: s =>
            // After pause, the step is unloaded and sequence status should be Idle (paused)
            s.loadedStep.isEmpty && s.status === SequenceStatus.Idle
      .assert

  }

  test("a hold that lands between two steps announces that the sequence was held") {
    val nextStep: EngineStep[IO] =
      EngineStep(id = stepId(2), executions = List(NonEmptyList.one(observe)))

    // Loads the next step with the hold already requested, as when it lands between two steps.
    val heldEngine: IO[Engine[IO]] =
      Engine.build[IO]: (eng, obsId, _, _) =>
        eng.requestSequenceHold(obsId) *>
          EngineHandle.modifySequenceState[IO](obsId)(
            SequenceState.loadedStep.replace(
              ExecutionZipper.currentify(nextStep).map(LoadedStep(DummyStepGen, _))
            )
          ) *>
          eng.startLoadedStep(obsId).as(SeqEvent.NullSeqEvent)

    val s0: EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(id = stepId(1), executions = List(NonEmptyList.one(action))),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    def notDone(v: (EventResult, EngineState[IO])): Boolean = v._1 match
      case EventResult.EngineUpdate(EngineEvent.SequenceHeld(_), _)     => false
      case EventResult.EngineUpdate(EngineEvent.SequenceComplete(_), _) => false
      case _                                                            => true

    val events: IO[List[(EventResult, EngineState[IO])]] =
      heldEngine.flatMap: eng =>
        eng.offer(startEvent(eng)) *>
          eng
            .process(PartialFunction.empty)(s0)
            .drop(1)
            .takeThrough(notDone)
            .compile
            .toList
            .timeout(1.minute)

    TestControl
      .executeEmbed(events)
      .map: evs =>
        val results: List[EventResult]         = evs.map(_._1)
        val lastSeq: Option[SequenceState[IO]] =
          evs.lastOption.flatMap(_._2.sequences.get(obsId)).map(_.seq)
        val held: Boolean                      = results.exists:
          case EventResult.EngineUpdate(EngineEvent.SequenceHeld(o), _) => o === obsId
          case _                                                        => false
        // Only the first step started: the one loaded with the hold on did not.
        val executingCount: Int                = results.count:
          case EventResult.EngineUpdate(EngineEvent.Executing(o), _) => o === obsId
          case _                                                     => false

        assert(held)
        assertEquals(executingCount, 1)
        assert(lastSeq.exists(s => s.status === SequenceStatus.Idle && s.loadedStep.nonEmpty))
  }

  test(
    "rewindStep (stop before observe) requested during configuration lets the config group " +
      "finish, then skips the exposure and goes idle without starting it"
  ) {
    def qs0(eng: Engine[IO]): EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.of(configureTcs,
                              configureInst,
                              triggerStopBeforeObserve(eng)
              ),                        // config group
              NonEmptyList.one(action), // post-config group, must not run
              NonEmptyList.one(observe) // observe group
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    // The sequence's status already flips to Idle as part of the same state update that later
    // *sends* the `SequenceHeld` event (see `Engine.nextExecution`), so stopping as soon as the
    // status is Idle would cut the stream one pull short of observing that event. Instead, keep
    // pulling through the `SequenceHeld`/`SequenceComplete` pair itself.
    def notDone(v: (EventResult, EngineState[IO])): Boolean = v._1 match
      case EventResult.EngineUpdate(EngineEvent.SequenceHeld(_), _)     => false
      case EventResult.EngineUpdate(EngineEvent.SequenceComplete(_), _) => false
      case _                                                            => true

    val m: fs2.Stream[IO, (EventResult, EngineState[IO])] =
      for {
        eng <- Stream.eval(executionEngine)
        _   <- Stream.eval(eng.offer(startEvent(eng)))
        u   <- eng
                 .process(PartialFunction.empty)(qs0(eng))
                 .drop(1)
                 .takeThrough(notDone)
      } yield u

    m.compile.toList
      .map: events =>
        val results = events.map(_._1)
        val lastSeq = events.lastOption.flatMap(_._2.sequences.get(obsId)).map(_.seq)

        val sequencePausedEmitted = results.exists {
          case EventResult.EngineUpdate(EngineEvent.SequenceHeld(o), _) => o == obsId
          case _                                                        => false
        }
        // Only the initial `Executing` (config group start) should have happened; neither the
        // post-config group nor the observe group must have been kicked off.
        val executingCount        = results.count {
          case EventResult.EngineUpdate(EngineEvent.Executing(o), _) => o == obsId
          case _                                                     => false
        }
        // Only the 3 config-group actions should have completed (the observe action never ran).
        val completedCount        = results.count {
          case EventResult.EngineUpdate(EngineEvent.Completed(o, _, _, _), _) => o == obsId
          case _                                                              => false
        }

        lastSeq.exists(s => s.loadedStep.isEmpty && s.status === SequenceStatus.Idle) &&
        sequencePausedEmitted &&
        executingCount === 1 &&
        completedCount === 3
      .assert
  }

  test(
    "stepInterruptRequested set while the observe group is running has no early effect: the step runs " +
      "through its remaining groups and the sequence pauses at the step end, as before"
  ) {
    def qs0(eng: Engine[IO]): EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.of(configureTcs, configureInst), // config group
              NonEmptyList.one(
                observeSettingStepInterruptRequested(eng)
              ),                                            // observe group: sets stepInterruptRequested
              NonEmptyList.one(action)                      // post-observe group (no Observe action)
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    // See the comment in the previous test: keep pulling through the pair that carries the
    // `SequenceHeld` event itself, since the status already reads Idle one pull earlier.
    def notDone(v: (EventResult, EngineState[IO])): Boolean = v._1 match
      case EventResult.EngineUpdate(EngineEvent.SequenceHeld(_), _)     => false
      case EventResult.EngineUpdate(EngineEvent.SequenceComplete(_), _) => false
      case _                                                            => true

    val m: fs2.Stream[IO, (EventResult, EngineState[IO])] =
      for {
        eng <- Stream.eval(executionEngine)
        _   <- Stream.eval(eng.offer(startEvent(eng)))
        u   <- eng
                 .process(PartialFunction.empty)(qs0(eng))
                 .drop(1)
                 .takeThrough(notDone)
      } yield u

    m.compile.toList
      .map: events =>
        val results = events.map(_._1)
        val lastSeq = events.lastOption.flatMap(_._2.sequences.get(obsId)).map(_.seq)

        val sequencePausedCount = results.count {
          case EventResult.EngineUpdate(EngineEvent.SequenceHeld(o), _) => o == obsId
          case _                                                        => false
        }
        // All 4 actions (2 config + 1 observe + 1 post-observe marker) must have completed: the
        // post-observe group was not skipped despite stepInterruptRequested being set mid-observe.
        val completedCount      = results.count {
          case EventResult.EngineUpdate(EngineEvent.Completed(o, _, _, _), _) => o == obsId
          case _                                                              => false
        }

        lastSeq.exists(s => s.loadedStep.isEmpty && s.status === SequenceStatus.Idle) &&
        sequencePausedCount === 1 &&
        completedCount === 4
      .assert
  }

  test(
    "rewindStep requested and then cancelled during configuration: both flags are set and then " +
      "cleared, and the step runs through the exposure to completion"
  ) {
    def qs0(eng: Engine[IO]): EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.of(configureTcs,
                              configureInst,
                              triggerRewindRequestAndCancel(eng)
              ),                        // config group
              NonEmptyList.one(action), // post-config group
              NonEmptyList.one(observe) // observe group
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    def notDone(v: (EventResult, EngineState[IO])): Boolean = v._1 match
      case EventResult.EngineUpdate(EngineEvent.SequenceHeld(_), _)     => false
      case EventResult.EngineUpdate(EngineEvent.SequenceComplete(_), _) => false
      case _                                                            => true

    val m: fs2.Stream[IO, (EventResult, EngineState[IO])] =
      for {
        eng <- Stream.eval(executionEngine)
        _   <- Stream.eval(eng.offer(startEvent(eng)))
        u   <- eng
                 .process(PartialFunction.empty)(qs0(eng))
                 .drop(1)
                 .takeThrough(notDone)
      } yield u

    m.compile.toList
      .map: events =>
        val results  = events.map(_._1)
        val statuses = events.flatMap(_._2.sequences.get(obsId)).map(_.seq.status)

        val sequenceHeldEmitted   = results.exists {
          case EventResult.EngineUpdate(EngineEvent.SequenceHeld(o), _) => o == obsId
          case _                                                        => false
        }
        val sequenceCompleteCount = results.count {
          case EventResult.EngineUpdate(EngineEvent.SequenceComplete(o), _) => o == obsId
          case _                                                            => false
        }
        val completedCount        = results.count {
          case EventResult.EngineUpdate(EngineEvent.Completed(o, _, _, _), _) => o == obsId
          case _                                                              => false
        }
        val rewindWasPending      = statuses.exists: st =>
          st.isRewindRequested && st.isStepInterruptRequested
        // After the cancellation the sequence keeps running with neither flag set.
        val rewindWasCancelled    = statuses.exists: st =>
          st.isRunning && !st.isRewindRequested && !st.isStepInterruptRequested

        // All 5 actions (3 config + 1 post-config + 1 observe) must have completed.
        rewindWasPending &&
        rewindWasCancelled &&
        !sequenceHeldEmitted &&
        sequenceCompleteCount === 1 &&
        completedCount === 5
      .assert
  }

  test(
    "cancelStepRewindRequest leaves an interrupt that was not raised by a rewind in place: the " +
      "sequence still stops before the exposure"
  ) {
    def qs0(eng: Engine[IO]): EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.of(configureTcs,
                              configureInst,
                              triggerStopAndCancelRewind(eng)
              ),                        // config group
              NonEmptyList.one(action), // post-config group, must not run
              NonEmptyList.one(observe) // observe group
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    def notDone(v: (EventResult, EngineState[IO])): Boolean = v._1 match
      case EventResult.EngineUpdate(EngineEvent.SequenceHeld(_), _)     => false
      case EventResult.EngineUpdate(EngineEvent.SequenceComplete(_), _) => false
      case _                                                            => true

    val m: fs2.Stream[IO, (EventResult, EngineState[IO])] =
      for {
        eng <- Stream.eval(executionEngine)
        _   <- Stream.eval(eng.offer(startEvent(eng)))
        u   <- eng
                 .process(PartialFunction.empty)(qs0(eng))
                 .drop(1)
                 .takeThrough(notDone)
      } yield u

    m.compile.toList
      .map: events =>
        val results = events.map(_._1)

        val sequenceHeldEmitted   = results.exists {
          case EventResult.EngineUpdate(EngineEvent.SequenceHeld(o), _) => o == obsId
          case _                                                        => false
        }
        val sequenceCompleteCount = results.count {
          case EventResult.EngineUpdate(EngineEvent.SequenceComplete(o), _) => o == obsId
          case _                                                            => false
        }
        val completedCount        = results.count {
          case EventResult.EngineUpdate(EngineEvent.Completed(o, _, _, _), _) => o == obsId
          case _                                                              => false
        }
        val lastSeq               = events.lastOption.flatMap(_._2.sequences.get(obsId)).map(_.seq)

        // Only the 3 config-group actions should have completed (the observe action never ran).
        lastSeq.exists(s => s.loadedStep.isEmpty && s.status === SequenceStatus.Idle) &&
        sequenceHeldEmitted &&
        sequenceCompleteCount === 0 &&
        completedCount === 3
      .assert
  }

  test(
    "rewindStep requested once the observe group has started is ignored: no flag is set and the " +
      "step runs to completion"
  ) {
    def qs0(eng: Engine[IO]): EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.of(configureTcs, configureInst),        // config group
              NonEmptyList.of(observe, triggerRewindRequest(eng)), // observe group
              NonEmptyList.one(action)                             // post-observe group
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    def notDone(v: (EventResult, EngineState[IO])): Boolean = v._1 match
      case EventResult.EngineUpdate(EngineEvent.SequenceHeld(_), _)     => false
      case EventResult.EngineUpdate(EngineEvent.SequenceComplete(_), _) => false
      case _                                                            => true

    val m: fs2.Stream[IO, (EventResult, EngineState[IO])] =
      for {
        eng <- Stream.eval(executionEngine)
        _   <- Stream.eval(eng.offer(startEvent(eng)))
        u   <- eng
                 .process(PartialFunction.empty)(qs0(eng))
                 .drop(1)
                 .takeThrough(notDone)
      } yield u

    m.compile.toList
      .map: events =>
        val results  = events.map(_._1)
        val statuses = events.flatMap(_._2.sequences.get(obsId)).map(_.seq.status)

        val sequenceHeldEmitted   = results.exists {
          case EventResult.EngineUpdate(EngineEvent.SequenceHeld(o), _) => o == obsId
          case _                                                        => false
        }
        val sequenceCompleteCount = results.count {
          case EventResult.EngineUpdate(EngineEvent.SequenceComplete(o), _) => o == obsId
          case _                                                            => false
        }
        val completedCount        = results.count {
          case EventResult.EngineUpdate(EngineEvent.Completed(o, _, _, _), _) => o == obsId
          case _                                                              => false
        }
        val anyFlagSet            = statuses.exists: st =>
          st.isRewindRequested || st.isStepInterruptRequested

        // All 5 actions (2 config + 2 observe-group + 1 post-observe) must have completed.
        !anyFlagSet &&
        !sequenceHeldEmitted &&
        sequenceCompleteCount === 1 &&
        completedCount === 5
      .assert
  }

  test(
    "resume execution from the non-running state in response to a resume command, rolling back a partially run step."
  ) {
    // Engine state with one idle sequence partially executed. Step partially done.
    val qs0: EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        SequenceState[IO](
          obsId = observationId(1),
          status = SequenceStatus.Running.Init,
          loadedStep = Some(
            LoadedStep(
              DummyStepGen,
              ExecutionZipper(
                id = stepId(2),
                pending = Nil,
                focus = Execution(List(observe)),
                done = List(NonEmptyList.of(actionCompleted, actionCompleted)),
                rolledback =
                  (Execution(List(configureTcs, configureInst)), List(NonEmptyList.one(observe)))
              )
            )
          ),
          currentSequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          singleRuns = Map.empty
        )
      )

    // This is done by ObserveEngineImpl
    // TODO: Move this whole test to ObserveEngineImplSuite?
    val initStartEvent =
      Event.modifyState[IO]:
        EngineHandle
          .modifySequenceState[IO](obsId): seq =>
            SequenceState.status.replace(SequenceStatus.Running.Starting)(seq.rollback)
          .as(SeqEvent.NullSeqEvent)

    val qs1 =
      for {
        eng <- executionEngine
        _   <- eng.offer(initStartEvent)
        _   <- eng.offer(startEvent(eng))
        u   <- eng
                 .process(PartialFunction.empty)(qs0)
                 .take(1)
                 .compile
                 .last
      } yield u.flatMap(_._2.sequences.get(obsId))

    qs1.map {
      _.map(_.seq).exists { s =>
        s.loadedStep.exists { z =>
          z.executionZipper.toEngineStep match {
            case EngineStep(_, List(ex1, ex2)) =>
              Execution(ex1.toList).actions.length == 2 &&
              Execution(ex2.toList).actions.length == 1
            case _                             => false
          }
        } && s.status.isRunning
      }
    }.assert

  }

  test("cancel a pause request in response to a cancel pause command.") {
    val qs0: EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        SequenceState[IO](
          obsId = observationId(1),
          status = SequenceStatus.Running(
            IsSequenceHoldRequested.Yes,
            IsRewindRequested.No,
            IsStepInterruptRequested.No,
            IsWaitingUserPrompt.No,
            IsWaitingNextStep.No,
            IsStarting.No
          ),
          loadedStep = Some(
            LoadedStep(
              DummyStepGen,
              ExecutionZipper(
                id = stepId(2),
                pending = Nil,
                focus = Execution(List(observe)),
                done = List(NonEmptyList.of(actionCompleted, actionCompleted)),
                rolledback =
                  (Execution(List(configureTcs, configureInst)), List(NonEmptyList.one(observe)))
              )
            )
          ),
          currentSequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          singleRuns = Map.empty
        )
      )

    val qs1 = for {
      eng <- executionEngine
      _   <- eng.offer(Event.cancelSequenceHoldRequest[IO](obsId, user))
      v   <- eng
               .process(PartialFunction.empty)(qs0)
               .take(1)
               .compile
               .last
               .map(_.map(_._2))
    } yield v

    qs1
      .map(x =>
        x.flatMap(_.sequences.get(obsId)).map(_.seq).exists { s =>
          s.status.isRunning
        }
      )
      .assert

  }

  test("engine should test pause command if step is not being executed.") {
    val qs0: EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.of(configureTcs, configureInst), // Execution
              NonEmptyList.one(observe)                     // Execution
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty
        )
      )

    val qss = for {
      eng <- executionEngine
      _   <- eng.offer(Event.requestSequenceHold[IO](obsId, user))
      v   <- eng
               .process(PartialFunction.empty)(qs0)
               .take(1)
               .compile
               .last
               .map(_.map(_._2))
    } yield v

    qss.map { x =>
      x.flatMap(_.sequences.get(obsId)).map(_.seq).exists { s =>
        s.loadedStep.exists { z =>
          z.executionZipper.toEngineStep match {
            case EngineStep(_, List(ex1, ex2)) =>
              Execution(ex1.toList).actions.length == 2 &&
              Execution(ex2.toList).actions.length == 1
            case _                             => false
          }
        } && (s.status === SequenceStatus.Idle)
      }
    }.assert
  }

  // TODO: Move this test to ObserveEngineImplSuite, since this is handled there now.
  // Be careful that start command doesn't run an already running sequence.
  // test("engine test start command if step is already running.") {
  //   def qs0(eng: Engine[IO]): EngineState[IO] =
  //     TestUtil.initStateWithSequence(
  //       obsId,
  //       initSeqState(
  //         obsId = obsId,
  //         loadedStep = EngineStep(
  //           id = stepId(1),
  //           executions = List(
  //             NonEmptyList.of(configureTcs, configureInst), // Execution
  //             NonEmptyList.one(triggerStart(eng)),          // Execution
  //             NonEmptyList.one(observe) // Execution
  //           )
  //         ),
  //         sequenceType = SequenceType.Science,
  //         breakpoints = Breakpoints.empty,
  //         SequenceStatus.Running.Init
  //       )
  //     )

  //   val qss = for {
  //     eng <- executionEngine
  //     _   <- eng.offer(Event.modifyState(eng.startLoadedStep(obsId).as(SeqEvent.NullSeqEvent)))
  //     v   <- eng
  //              .process(PartialFunction.empty)(qs0(eng))
  //              .drop(1)
  //              .takeThrough(a => !isFinished(a._2.sequences(obsId).seq.status))
  //              .compile
  //              .toVector
  //   } yield v

  //   qss.map { x =>
  //     val actionsCompleted = x.map(_._1).collect { case EngineUpdate(x: Completed[?], _) => x }
  //     assertEquals(actionsCompleted.length, 4)

  //     val executionsCompleted = x.map(_._1).collect { case EngineUpdate(x: Executed, _) => x }
  //     assertEquals(executionsCompleted.length, 3)

  //     val sequencesCompleted =
  //       x.map(_._1).collect { case EngineUpdate(x: SequenceComplete, _) => x }
  //     assertEquals(sequencesCompleted.length, 1)

  //     x.lastOption
  //       .flatMap(_._2.sequences.get(obsId))
  //       .map(_.seq)
  //       .exists { s =>
  //         s.loadedStep.isEmpty && s.status === SequenceStatus.Completed
  //       }
  //   }.assert
  // }

  // For this test, one of the actions in the step must produce an error as result.
  test("engine should stop execution and propagate error when an Action ends in error.") {
    val errMsg               = "Dummy error"
    val qs0: EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.of(configureTcs, configureInst), // Execution
              NonEmptyList.one(error(errMsg)),
              NonEmptyList.one(observe)
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    val qs1 = runToCompletionLastIO(qs0)

    qs1.map { x =>
      x.flatMap(_.sequences.get(obsId)).map(_.seq).exists { s =>
        s.loadedStep.exists { z =>
          z.executionZipper.toEngineStep match {
            // Check that the sequence stopped midway
            case EngineStep(_, List(ex1, ex2, ex3)) =>
              Execution(ex1.toList).results.length == 2 && Execution(
                ex2.toList
              ).results.length == 1 && Execution(ex3.toList).actions.length == 1
            case _                                  => false
          }
        } && (s.status == SequenceStatus.Failed(errMsg)) // And that it ended in error
      }
    }.assert
  }

  test(
    "engine should complete execution and propagate error when a partial Action ends in error."
  ) {
    val errMsg               = "Dummy error"
    val (ref, action)        = errorSet1(errMsg)
    val qs0: EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.one(action)
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    val qs1 = runToCompletionLastIO(qs0)

    qs1.map { x =>
      x.flatMap(_.sequences.get(obsId)).map(_.seq).exists { s =>
        s.loadedStep.isEmpty && s.status === SequenceStatus.Completed
      }
    }.assert *>
      ref.get.map(_ === 1).assert

  }

  test("engine should mark a step as aborted if the action ends as aborted") {
    val qs0: EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.one(aborted)
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    val qs1 = runToCompletionLastIO(qs0)

    qs1.map { x =>
      x.flatMap(_.sequences.get(obsId)).map(_.seq).exists { s =>
        // And that it ended in aborted
        s.status === SequenceStatus.Aborted
      }
    }.assert
  }

  test("engine should stop execution and propagate error when a single partial Action fails") {
    val errMsg               = "Dummy error"
    val qs0: EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.one(errorSet2(errMsg))
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    val qs1 = runToCompletionLastIO(qs0)

    qs1.map { x =>
      x.flatMap(_.sequences.get(obsId)).map(_.seq).exists { s =>
        // Without the error we should have a value 2
        // And that it ended in error
        s.status === SequenceStatus.Failed(errMsg)
      }
    }.assert
  }

  test("engine should let fatal errors bubble") {
    val errMsg               = "Dummy error"
    val qs0: EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.one(fatalError(errMsg))
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    interceptIO[RuntimeException](runToCompletionLastIO(qs0))

  }

  test("engine should record a partial result and continue execution.") {

    // For result types
    case class RetValDouble(v: Double)     extends Result.RetVal
    case class PartialValDouble(v: Double) extends Result.PartialVal

    val qs0: EngineState[IO] =
      TestUtil.initStateWithSequence(
        obsId,
        initSeqState(
          obsId = obsId,
          loadedStep = EngineStep(
            id = stepId(1),
            executions = List(
              NonEmptyList.one(
                Action(
                  ActionType.Undefined,
                  Stream
                    .emits(
                      List(
                        Result.Partial(PartialValDouble(0.5)),
                        Result.OK(RetValDouble(1.0))
                      )
                    )
                    .covary[IO],
                  Action.State(Action.ActionState.Idle, Nil)
                )
              )
            )
          ),
          sequenceType = SequenceType.Science,
          breakpoints = Breakpoints.empty,
          SequenceStatus.Running.Init
        )
      )

    val qss: IO[List[EngineState[IO]]] = runToCompletionAllIO(qs0)

    qss.map { x =>
      val a1: List[EngineState[IO]] = x.drop(1)
      val a: Boolean                =
        a1.headOption.flatMap(y => y.sequences.get(obsId)).map(_.seq) match
          case Some(s) =>
            s.loadedStep.exists { z =>
              z.focus.execution.headOption match {
                case Some(
                      Action(_, _, Action.State(Action.ActionState.Started, v :: _), _)
                    ) =>
                  v == PartialValDouble(0.5)
                case _ => false
              }
            } && s.status.isRunning
          case _       => false
      val b: Boolean                =
        x.lastOption.flatMap(_.sequences.get(obsId)).map(_.seq) match {
          case Some(s) =>
            s.loadedStep.isEmpty && s.status === SequenceStatus.Completed
          case _       => false
        }

      a && b
    }.assert

  }

  test("uncurrentify should be None when not all executions are completed") {
    assert(stepz0.uncurrentify.isEmpty)
    assert(stepza0.uncurrentify.isEmpty)
    assert(stepza1.uncurrentify.isEmpty)
    assert(stepzr0.uncurrentify.isEmpty)
    assert(stepzr1.uncurrentify.nonEmpty)
    assert(stepzr2.uncurrentify.nonEmpty)
    assert(stepzar0.uncurrentify.isEmpty)
    assert(stepzar1.uncurrentify.isEmpty)
  }

  test("next should be None when there are no more pending executions") {
    assert(stepz0.withNextExecution.isEmpty)
    assert(stepza0.withNextExecution.isEmpty)
    assert(stepza1.withNextExecution.nonEmpty)
    assert(stepzr0.withNextExecution.isEmpty)
    assert(stepzr1.withNextExecution.isEmpty)
    assert(stepzr2.withNextExecution.isEmpty)
    assert(stepzar0.withNextExecution.isEmpty)
    assert(stepzar1.withNextExecution.nonEmpty)
  }

  val step0: EngineStep[IO] = EngineStep(stepId(1), Nil)
  val step1: EngineStep[IO] = EngineStep(stepId(1), List(NonEmptyList.one(action)))
  val step2: EngineStep[IO] =
    EngineStep(stepId(2), List(NonEmptyList.of(action, action), NonEmptyList.one(action)))

  test("currentify should be None only when a EngineStep is empty of executions") {
    assert(
      ExecutionZipper
        .currentify(EngineStep(stepId(1), Nil))
        .isEmpty
    )
    assert(ExecutionZipper.currentify(step0).isEmpty)
    assert(ExecutionZipper.currentify(step1).nonEmpty)
    assert(ExecutionZipper.currentify(step2).nonEmpty)
  }

  test("status should be completed when it doesn't have any executions") {
    assertEquals(stepz0.toEngineStep.status, StepState.Completed)
  }

  test("status should be Error when at least one Action failed") {
    assert(
      ExecutionZipper(
        id = stepId(1),
        pending = Nil,
        focus = Execution(List(action, actionFailed, actionCompleted)),
        done = Nil,
        rolledback = (Execution(List(action, action, action)), Nil)
      ).toEngineStep.status === StepState.Failed("Dummy error")
    )
  }

  test("status should be Completed when all actions succeeded") {
    assert(
      ExecutionZipper(
        id = stepId(1),
        pending = Nil,
        focus = Execution(List(actionCompleted, actionCompleted, actionCompleted)),
        done = Nil,
        rolledback = (Execution(List(action, action, action)), Nil)
      ).toEngineStep.status === StepState.Completed
    )
  }

  test("status should be Running when there are both actions and results") {
    assert(
      ExecutionZipper(
        id = stepId(1),
        pending = Nil,
        focus = Execution(List(actionCompleted, action, actionCompleted)),
        done = Nil,
        rolledback = (Execution(List(action, action, action)), Nil)
      ).toEngineStep.status === StepState.Running
    )
  }

  test("status should be Pending when there are only pending actions") {
    assert(
      ExecutionZipper(
        id = stepId(1),
        pending = Nil,
        focus = Execution(List(action, action, action)),
        done = Nil,
        rolledback = (Execution(List(action, action, action)), Nil)
      ).toEngineStep.status === StepState.Pending
    )
  }

}
