package io.github.sndnv.owe.runtime.session

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.text.TextRef
import io.github.sndnv.owe.protocol.session.CheckpointTaken
import io.github.sndnv.owe.protocol.session.ClientMessage
import io.github.sndnv.owe.protocol.session.Control
import io.github.sndnv.owe.protocol.session.ControlOutcome
import io.github.sndnv.owe.protocol.session.Input
import io.github.sndnv.owe.protocol.session.InputOutcome
import io.github.sndnv.owe.protocol.session.LoopState
import io.github.sndnv.owe.protocol.session.Probe
import io.github.sndnv.owe.protocol.session.ProbeOutcome
import io.github.sndnv.owe.protocol.session.Replayed
import io.github.sndnv.owe.protocol.session.ServerMessage
import io.github.sndnv.owe.protocol.session.SessionFailure
import io.github.sndnv.owe.protocol.session.Text
import io.github.sndnv.owe.runtime.loop.LoopListener
import io.github.sndnv.owe.runtime.loop.TickLoop
import io.github.sndnv.owe.runtime.observability.TickMetrics
import io.github.sndnv.owe.runtime.text.TextFormatter
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.tick.TraceEvent

import java.util.concurrent.ConcurrentSkipListMap
import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.atomic.AtomicReference
import scala.collection.immutable.SortedSet
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

final class SessionHub(
  execute: (TickLoop.Access => Unit) => Unit,
  formatter: TextFormatter,
  settings: SessionHub.Settings,
  clock: () => Long = () => System.nanoTime()
) extends LoopListener {
  private val identifiers: AtomicLong = AtomicLong()
  private val sessions: mutable.TreeMap[Long, SessionState] = mutable.TreeMap.empty
  private val connecting: ConcurrentSkipListMap[Long, (Link, Set[SessionHub.Capability])] = ConcurrentSkipListMap()
  private val failure: AtomicReference[Option[String]] = AtomicReference(None)
  private var loop: LoopState = LoopState()

  def connect(link: Link, capabilities: Set[SessionHub.Capability]): SessionHub.Connection = {
    val id = identifiers.getAndIncrement()
    val probes = AtomicReference[Option[Probe]](None)
    def dispatch(access: TickLoop.Access, message: ClientMessage.Message): Unit =
      sessions.get(id).foreach(session => handle(access = access, id = id, session = session, message = message))
    connecting.put(id, (link, capabilities)): Unit
    if (failure.get.isDefined) refuse(id)
    execute(_ =>
      Option(connecting.remove(id)).foreach(_ => sessions.update(id, SessionState(link = link, capabilities = capabilities)))
    )
    new SessionHub.Connection {
      override def receive(message: ClientMessage): Unit =
        message.message match {
          case ClientMessage.Message.Probe(probe) =>
            if (probes.getAndSet(Some(probe)).isEmpty)
              execute(access => probes.getAndSet(None).foreach(latest => dispatch(access, ClientMessage.Message.Probe(latest))))
          case other =>
            execute(access => dispatch(access, other))
        }

      override def disconnect(): Unit = execute(_ => sessions.remove(id): Unit)
    }
  }

  override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = {
    results.foreach { result =>
      val id = Requests.sessionOf(result.sequence)
      val sequence = Requests.sequenceOf(result.sequence)
      sessions.get(id).foreach { session =>
        if (session.outstanding.remove(sequence))
          send(
            id = id,
            session = session,
            message = ServerMessage.Message.InputOutcome(
              Outcomes.input(sequence = sequence, outcome = result.outcome, text = text(session, _))
            )
          )
      }
    }
    inputs.headOption.foreach { first =>
      execute { access =>
        if (access.simulation.tick == first.tick) publishAll(simulation = access.simulation, force = true)
      }
    }
  }

  override def stepped(simulation: Simulation): Unit =
    publishAll(simulation = simulation, force = loop.paused)

  override def measured(metrics: TickMetrics): Unit = {
    val now = clock()
    sessions.toVector.foreach { (id, session) =>
      if (session.capabilities.contains(SessionHub.Capability.Debug))
        session.subscription.foreach { subscription =>
          session.totals.add(metrics)
          if (!session.owed && (loop.paused || session.totals.due(now = now, rate = subscription.rate)))
            send(id = id, session = session, message = ServerMessage.Message.Perf(session.totals.take(now)))
        }
    }
  }

  override def replayed(simulation: Simulation): Unit = {
    sessions.toVector.foreach { (id, session) =>
      session.outstanding.toVector.foreach { sequence =>
        reject(id = id, session = session, sequence = sequence, reason = SessionRejection.InputDiscarded.text)
      }
      session.outstanding.clear()
      session.reset()
    }
    publishAll(simulation = simulation, force = true)
  }

  override def changed(state: TickLoop.State): Unit = {
    loop = Replication.loopState(state)
    execute { access =>
      sessions.toVector.foreach { (id, session) =>
        if (!session.shows(loop)) publish(simulation = access.simulation, id = id, session = session, force = true)
      }
    }
  }

  override def failed(error: Throwable): Unit = {
    sessions.toVector.foreach((id, session) =>
      fail(id = id, session = session, rejection = SessionRejection.LoopFailed, fatal = true)
    )
    failure.set(Some(formatter.format(text = SessionRejection.LoopFailed.text, language = SessionState.DefaultLanguage)))
    connecting.keySet.asScala.toVector.foreach(refuse)
  }

  override def watched: SortedSet[EntityId] =
    sessions.values.foldLeft(SortedSet.empty[EntityId])(_ ++ _.traced)

  override def traced(tick: Tick, events: Vector[TraceEvent]): Unit =
    sessions.toVector.foreach { (id, session) =>
      val own = events.filter(event => session.traced.contains(event.entity))
      if (own.nonEmpty && !session.owed)
        send(id = id, session = session, message = ServerMessage.Message.TraceEvents(Outcomes.trace(tick = tick, events = own)))
    }

  private def handle(access: TickLoop.Access, id: Long, session: SessionState, message: ClientMessage.Message): Unit = {
    loop = Replication.loopState(access.state)
    message match {
      case ClientMessage.Message.Hello(hello) =>
        session.greeted = true
        session.language = hello.language
        send(
          id = id,
          session = session,
          message = ServerMessage.Message.Welcome(
            Replication.welcome(access = access, capabilities = session.capabilities, maxRate = settings.maxRate)
          )
        )
      case _ if !session.greeted =>
        fail(id = id, session = session, rejection = SessionRejection.HelloRequired, fatal = true)
      case ClientMessage.Message.Subscribe(subscribe) =>
        permitted(session = session, capability = SessionHub.Capability.Observe).flatMap { _ =>
          SessionState.Subscription.from(simulation = access.simulation, subscribe = subscribe, maxRate = settings.maxRate)
        } match {
          case Left(rejection) =>
            fail(id = id, session = session, rejection = rejection, fatal = false)
          case Right(subscription) =>
            session.subscribe(subscription)
            publish(simulation = access.simulation, id = id, session = session, force = true)
        }
      case ClientMessage.Message.Ack(ack) =>
        session.acknowledge(ack.tick)
        if (session.owed) {
          session.owed = false
          publish(simulation = access.simulation, id = id, session = session, force = true)
        }
      case ClientMessage.Message.Input(input) =>
        this.input(access = access, id = id, session = session, input = input)
      case ClientMessage.Message.Probe(probe) =>
        this.probe(access = access, id = id, session = session, probe = probe)
      case ClientMessage.Message.Inspect(inspect) =>
        watching(session = session, values = inspect.entities) match {
          case Left(rejection) =>
            fail(id = id, session = session, rejection = rejection, fatal = false)
          case Right(entities) =>
            session.inspected = entities
            publish(simulation = access.simulation, id = id, session = session, force = true)
        }
      case ClientMessage.Message.Trace(trace) =>
        watching(session = session, values = trace.entities) match {
          case Left(rejection) => fail(id = id, session = session, rejection = rejection, fatal = false)
          case Right(entities) => session.traced = entities
        }
      case ClientMessage.Message.Control(control) =>
        this.control(access = access, session = session, control = control) match {
          case Left(reason) =>
            send(
              id = id,
              session = session,
              message = ServerMessage.Message.ControlOutcome(
                ControlOutcome(ControlOutcome.Outcome.Rejected(Outcomes.rejected(text(session, reason))))
              )
            )
          case Right(outcome) =>
            outcome.foreach { found =>
              send(id = id, session = session, message = ServerMessage.Message.ControlOutcome(ControlOutcome(found)))
            }
        }
      case ClientMessage.Message.Empty =>
        fail(id = id, session = session, rejection = SessionRejection.InvalidRequest, fatal = false)
    }
  }

  private def input(access: TickLoop.Access, id: Long, session: SessionState, input: Input): Unit = {
    val accepted = for {
      _ <- permitted(session = session, capability = SessionHub.Capability.Input).left.map(_.text)
      _ <- Either.cond(!session.outstanding.contains(input.sequence), (), Rejection.Engine.DuplicateInput.text)
      action <- Requests.input(session = id, input = input, tick = access.simulation.tick).left.map(_.text)
    } yield action
    accepted match {
      case Left(reason) =>
        reject(id = id, session = session, sequence = input.sequence, reason = reason)
      case Right(action) =>
        session.outstanding += input.sequence
        access.submit(action)
    }
  }

  private def probe(access: TickLoop.Access, id: Long, session: SessionState, probe: Probe): Unit = {
    val outcome = permitted(session = session, capability = SessionHub.Capability.Input).flatMap { _ =>
      Requests.probe(session = id, probe = probe)
    } match {
      case Left(rejection) =>
        ProbeOutcome(
          sequence = probe.sequence,
          outcome = ProbeOutcome.Outcome.Rejected(Outcomes.rejected(text(session, rejection.text)))
        )
      case Right((space, action)) =>
        Outcomes.probe(
          sequence = probe.sequence,
          result = access.simulation.probe(space = space, player = SessionHub.Player, action = action),
          text = text(session, _)
        )
    }
    send(id = id, session = session, message = ServerMessage.Message.ProbeOutcome(outcome))
  }

  private def control(
    access: TickLoop.Access,
    session: SessionState,
    control: Control
  ): Either[TextRef, Option[ControlOutcome.Outcome]] = {
    val required = if (control.command.isChecksums) SessionHub.Capability.Debug else SessionHub.Capability.Control
    permitted(session = session, capability = required).left.map(_.text).flatMap(_ => command(access, control.command))
  }

  private def command(access: TickLoop.Access, command: Control.Command): Either[TextRef, Option[ControlOutcome.Outcome]] =
    command match {
      case Control.Command.Pause(_) =>
        access.pause()
        Right(None)
      case Control.Command.Resume(_) =>
        access.resume()
        Right(None)
      case Control.Command.Step(step) =>
        access.step(step.ticks).map(_ => None).left.map(_.text)
      case Control.Command.Speed(speed) =>
        access.speed(speed.percent).map(_ => None).left.map(_.text)
      case Control.Command.Checkpoint(_) =>
        access
          .checkpoint()
          .map(tick => Some(ControlOutcome.Outcome.Checkpoint(CheckpointTaken(tick.value))))
          .left
          .map(_.text)
      case Control.Command.ReplayFrom(replay) =>
        Requests
          .tick(replay.tick)
          .left
          .map(_.text)
          .flatMap(tick => access.replayFrom(tick).left.map(_.text))
          .map(tick => Some(ControlOutcome.Outcome.Replayed(Replayed(tick.value))))
      case Control.Command.Checksums(_) =>
        access.checksums().map(found => Some(ControlOutcome.Outcome.Checksums(Outcomes.checksums(found)))).left.map(_.text)
      case Control.Command.Empty =>
        Left(SessionRejection.InvalidRequest.text)
    }

  private def watching(session: SessionState, values: Seq[Long]): Either[SessionRejection, SortedSet[EntityId]] =
    permitted(session = session, capability = SessionHub.Capability.Debug).flatMap(_ => Requests.entities(values))

  private def permitted(session: SessionState, capability: SessionHub.Capability): Either[SessionRejection, Unit] =
    Either.cond(session.capabilities.contains(capability), (), SessionRejection.CapabilityMissing)

  private def publishAll(simulation: Simulation, force: Boolean): Unit =
    sessions.toVector.foreach((id, session) => publish(simulation = simulation, id = id, session = session, force = force))

  private def publish(simulation: Simulation, id: Long, session: SessionState, force: Boolean): Unit =
    session.subscription.foreach { subscription =>
      val now = clock()
      if (session.hasRoom(settings.window)) {
        if (force || session.due(now = now, rate = subscription.rate)) {
          val hud = Replication.hud(simulation = simulation, space = subscription.space, loop = loop).map(text(session, _))
          val snapshot = session.snapshot(simulation = simulation, subscription = subscription, loop = loop, hud = hud, now = now)
          send(id = id, session = session, message = ServerMessage.Message.Snapshot(snapshot))
        }
      } else session.owed = true
    }

  private def reject(id: Long, session: SessionState, sequence: Long, reason: TextRef): Unit =
    send(
      id = id,
      session = session,
      message = ServerMessage.Message.InputOutcome(
        InputOutcome(sequence = sequence, outcome = InputOutcome.Outcome.Rejected(Outcomes.rejected(text(session, reason))))
      )
    )

  private def fail(id: Long, session: SessionState, rejection: SessionRejection, fatal: Boolean): Unit = {
    send(
      id = id,
      session = session,
      message = ServerMessage.Message.Failure(SessionFailure(reason = Some(text(session, rejection.text)), fatal = fatal))
    )
    if (fatal) {
      sessions.remove(id)
      try session.link.close()
      catch { case NonFatal(_) => () }
    }
  }

  private def refuse(id: Long): Unit =
    for {
      (link, capabilities) <- Option(connecting.remove(id))
      text <- failure.get
    } {
      val key = if (capabilities.contains(SessionHub.Capability.Debug)) SessionRejection.LoopFailed.text.key else ""
      try
        link.send(
          ServerMessage(
            message = ServerMessage.Message.Failure(SessionFailure(reason = Some(Text(text = text, key = key)), fatal = true))
          )
        )
      catch { case NonFatal(_) => () }
      try link.close()
      catch { case NonFatal(_) => () }
    }

  private def send(id: Long, session: SessionState, message: ServerMessage.Message): Unit =
    try session.link.send(ServerMessage(message = message))
    catch { case NonFatal(_) => sessions.remove(id): Unit }

  private def text(session: SessionState, reference: TextRef): Text =
    Text(
      text = formatter.format(text = reference, language = session.language),
      key = if (session.capabilities.contains(SessionHub.Capability.Debug)) reference.key else ""
    )
}

object SessionHub {
  val Player: PlayerId = PlayerId(0)

  final case class Settings(window: Int, maxRate: Int) {
    require(window > 0, s"Snapshot window must be positive but [$window] provided")
    require(maxRate > 0, s"Maximum update rate must be positive but [$maxRate] provided")
  }

  enum Capability {
    case Observe, Input, Control, Debug
  }

  trait Connection {
    def receive(message: ClientMessage): Unit

    def disconnect(): Unit
  }
}
