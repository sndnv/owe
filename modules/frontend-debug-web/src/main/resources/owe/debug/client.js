import * as protocol from "./protocol.js";
import { Capability } from "./protocol.js";
import { Replica } from "./replica.js";

export const MaxSteps = 10000;

function sameArea(left, right) {
  return left.x === right.x && left.y === right.y && left.width === right.width && left.height === right.height;
}

function resultOf(outcome) {
  if (outcome.accepted !== undefined) {
    return "accepted";
  }
  return outcome.partial !== undefined ? "partial" : "rejected";
}

export class DebugClient {
  #reprobe = undefined;

  constructor({ send, language, clock, listener, limit }) {
    this.transmit = send;
    this.language = language;
    this.clock = clock;
    this.listener = listener;
    this.limit = limit;
    this.welcome = undefined;
    this.capabilities = new Set();
    this.subscription = undefined;
    this.replica = undefined;
    this.space = 0;
    this.sequence = 0;
    this.pending = new Map();
    this.outcomes = [];
    this.accepted = [];
    this.probeSequence = 0;
    this.probeOutcome = undefined;
    this.inspected = new Set();
    this.traced = new Set();
    this.traces = [];
    this.perf = undefined;
    this.controlOutcome = undefined;
    this.failure = undefined;
    this.closed = false;
  }

  opened() {
    this.#send(protocol.hello(this.language));
  }

  disconnected() {
    this.closed = true;
    this.listener("closed");
  }

  can(capability) {
    return this.capabilities.has(capability);
  }

  receive(text) {
    const { kind, body } = protocol.decode(text);
    switch (kind) {
      case "welcome":
        this.welcome = body;
        this.capabilities = new Set(body.capabilities);
        break;
      case "snapshot":
        this.#snapshot(body);
        break;
      case "inputOutcome":
        this.#inputOutcome(body);
        break;
      case "probeOutcome":
        if (Number(body.sequence) !== this.probeSequence) {
          return;
        }
        this.probeOutcome = body;
        break;
      case "traceEvents":
        this.#keep(this.traces, ...body.events.map((event) => ({ tick: Number(body.tick), ...event })));
        break;
      case "perf":
        this.perf = body;
        break;
      case "controlOutcome":
        this.controlOutcome = body;
        if (body.replayed !== undefined) {
          this.accepted = [];
        }
        break;
      case "failure":
        this.failure = body;
        this.closed = this.closed || body.fatal;
        break;
      default:
        return;
    }
    this.listener(kind);
  }

  subscribe({ space, viewport, overlays, detail, rate }) {
    if (!this.can(Capability.Observe)) {
      return false;
    }
    const description = this.welcome.spaces.find((candidate) => candidate.id === space);
    this.subscription = {
      space,
      viewport: { ...viewport },
      overlays: [...overlays],
      detail,
      rate: Math.min(rate, this.welcome.maxRate)
    };
    this.space = space;
    this.replica = new Replica({ chunkSize: this.welcome.chunkSize, width: description.width, height: description.height });
    this.#send(protocol.subscribe(this.subscription));
    return true;
  }

  change(changes) {
    return this.subscription !== undefined && this.subscribe({ ...this.subscription, ...changes });
  }

  follow(camera, width, height) {
    const current = this.subscription;
    if (current === undefined) {
      return false;
    }
    const detail = camera.detail();
    if (detail === current.detail && camera.covers(current.viewport, width, height)) {
      return false;
    }
    const viewport = camera.viewport(width, height);
    if (detail === current.detail && sameArea(viewport, current.viewport)) {
      return false;
    }
    return this.subscribe({ ...current, viewport, detail });
  }

  place(spec) {
    return this.#input(protocol.core.place(spec), undefined);
  }

  demolish(area) {
    return this.#input(protocol.core.demolish(area), undefined);
  }

  placeLine(spec) {
    return this.#input(protocol.core.placeLine(spec), undefined);
  }

  placeArea(spec) {
    return this.#input(protocol.core.placeArea(spec), undefined);
  }

  undo() {
    const target = this.accepted.at(-1);
    return target === undefined ? undefined : this.#input(protocol.core.undo(target), target);
  }

  moduleAction(spec) {
    if (!this.can(Capability.Input)) {
      return undefined;
    }
    const sequence = ++this.sequence;
    this.pending.set(sequence, { action: { module: spec }, undoes: undefined, undoable: false });
    this.#send(protocol.moduleInput(sequence, this.space, spec));
    return sequence;
  }

  probe(action) {
    return this.#probe(action, () => this.probe(action));
  }

  probeUndo() {
    const target = this.accepted.at(-1);
    if (target === undefined) {
      this.clearProbe();
      return undefined;
    }
    return this.#probe(protocol.core.undo(target), () => this.probeUndo());
  }

  clearProbe() {
    this.probeSequence += 1;
    this.probeOutcome = undefined;
    this.#reprobe = undefined;
  }

  inspect(ids) {
    if (!this.can(Capability.Debug)) {
      return false;
    }
    this.inspected = new Set(ids);
    this.#send(protocol.inspect(this.inspected));
    return true;
  }

  trace(ids) {
    if (!this.can(Capability.Debug)) {
      return false;
    }
    this.traced = new Set(ids);
    this.#send(protocol.trace(this.traced));
    return true;
  }

  toggleInspected(id) {
    return this.inspect(this.#toggled(this.inspected, id));
  }

  toggleTraced(id) {
    return this.trace(this.#toggled(this.traced, id));
  }

  pause() {
    return this.#control(protocol.control.pause(), Capability.Control);
  }

  resume() {
    return this.#control(protocol.control.resume(), Capability.Control);
  }

  step(ticks) {
    return this.#control(protocol.control.step(Math.min(MaxSteps, Math.max(1, Math.trunc(ticks)))), Capability.Control);
  }

  speed(percent) {
    return this.#control(protocol.control.speed(percent), Capability.Control);
  }

  checkpoint() {
    return this.#control(protocol.control.checkpoint(), Capability.Control);
  }

  replayFrom(tick) {
    return this.#control(protocol.control.replayFrom(tick), Capability.Control);
  }

  checksums() {
    return this.#control(protocol.control.checksums(), Capability.Debug);
  }

  #snapshot(snapshot) {
    const replica = this.replica;
    if (snapshot.space === this.space && (snapshot.full || replica.started)) {
      if (!replica.apply(snapshot, this.clock())) {
        this.subscribe(this.subscription);
      }
    }
    this.#send(protocol.ack(snapshot.tick));
  }

  #inputOutcome(outcome) {
    const sequence = Number(outcome.sequence);
    const pending = this.pending.get(sequence);
    const result = resultOf(outcome);
    this.pending.delete(sequence);
    if (pending?.undoes !== undefined) {
      this.accepted = this.accepted.filter((candidate) => candidate !== pending.undoes);
    } else if (pending?.undoable && result !== "rejected") {
      this.#keep(this.accepted, sequence);
    }
    this.#keep(this.outcomes, {
      sequence,
      action: pending === undefined ? undefined : pending.action,
      result,
      reason: result === "rejected" ? outcome.rejected.reason : undefined,
      skipped: result === "partial" ? outcome.partial.skipped : []
    });
    this.#reprobe?.();
  }

  #probe(action, again) {
    if (!this.can(Capability.Input)) {
      return undefined;
    }
    this.probeSequence += 1;
    this.probeOutcome = undefined;
    this.#reprobe = again;
    this.#send(protocol.probe(this.probeSequence, this.space, action));
    return this.probeSequence;
  }

  #input(action, undoes) {
    if (!this.can(Capability.Input)) {
      return undefined;
    }
    const sequence = ++this.sequence;
    this.pending.set(sequence, { action, undoes, undoable: undoes === undefined });
    this.#send(protocol.input(sequence, this.space, action));
    return sequence;
  }

  #control(message, capability) {
    if (!this.can(capability)) {
      return false;
    }
    this.#send(message);
    return true;
  }

  #toggled(ids, id) {
    const next = new Set(ids);
    if (next.has(id)) {
      next.delete(id);
    } else {
      next.add(id);
    }
    return next;
  }

  #keep(list, ...items) {
    list.push(...items);
    list.splice(0, Math.max(0, list.length - this.limit));
  }

  #send(message) {
    this.transmit(protocol.encode(message));
  }
}
