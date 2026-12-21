import { describe, it } from "node:test";
import assert from "node:assert/strict";
import contract from "../contract/owe/contract/session-messages.json" with { type: "json" };
import { DebugClient, MaxSteps } from "../../main/resources/owe/debug/client.js";
import { Camera } from "../../main/resources/owe/debug/camera.js";
import { Capability, Detail } from "../../main/resources/owe/debug/protocol.js";

const server = contract.server;
const house = "4294967297";
const walker = "8589934594";
const place = { type: "transit.house", x: 2, y: 3, orientation: 1 };
const subscription = {
  space: 0,
  viewport: { x: -16, y: 0, width: 48, height: 32 },
  overlays: ["transit.desirability"],
  detail: Detail.Tiles,
  rate: 10
};

function text(message) {
  return JSON.stringify(message);
}

function connect(capabilities = Object.values(Capability)) {
  const session = { sent: [], events: [], now: 1000 };
  session.client = new DebugClient({
    send: (message) => session.sent.push(JSON.parse(message)),
    language: "en",
    clock: () => session.now,
    listener: (kind) => session.events.push(kind),
    limit: 3
  });
  session.client.opened();
  session.client.receive(text({ welcome: { ...server.welcome.welcome, capabilities } }));
  session.drain = () => session.sent.splice(0, session.sent.length);
  return session;
}

function outcome(sequence, result) {
  return text({ inputOutcome: { ...result, sequence: String(sequence) } });
}

const accepted = { accepted: {} };
const rejected = server.inputRejected.inputOutcome;

describe("client", () => {
  it("greets, subscribes after the welcome and acknowledges every snapshot", () => {
    const session = connect();
    const greeting = session.drain();
    const subscribed = session.client.subscribe(subscription);
    const request = session.drain();
    session.client.receive(text(server.snapshotFull));
    session.client.receive(text(server.snapshotDelta));

    assert.deepEqual(greeting, [contract.client.hello]);
    assert.equal(subscribed, true);
    assert.deepEqual(request, [contract.client.subscribe]);
    assert.deepEqual(session.drain(), [{ ack: { tick: "12" } }, contract.client.ack]);
    assert.deepEqual(session.events, ["welcome", "snapshot", "snapshot"]);
    assert.equal(session.client.welcome.module, "testbed-transit");
    assert.equal(session.client.replica.tick, 13);
    assert.equal(session.client.replica.receivedAt, 1000);
    assert.deepEqual([session.client.replica.width, session.client.replica.height], [20, 18]);
  });

  it("waits for a full snapshot, ignores other spaces and resubscribes when out of step", () => {
    const session = connect();
    session.client.subscribe(subscription);
    session.client.receive(text(server.snapshotDelta));
    const waiting = session.client.replica.started;
    session.client.receive(text({ snapshot: { ...server.snapshotFull.snapshot, space: 1 } }));
    const elsewhere = session.client.replica.started;
    session.client.receive(text(server.snapshotFull));
    const first = session.client.replica;
    session.drain();
    session.client.receive(text({ snapshot: { ...server.snapshotDelta.snapshot, baseTick: "11" } }));

    assert.deepEqual([waiting, elsewhere, first.tick], [false, false, 12]);
    assert.deepEqual(session.drain(), [contract.client.subscribe, contract.client.ack]);
    assert.notEqual(session.client.replica, first);
    assert.equal(session.client.replica.started, false);
  });

  it("changes and follows its subscription", () => {
    const session = connect();
    const camera = new Camera({ chunkSize: 16, tileSize: 10, minimumTileSize: 2, maximumTileSize: 40, chunksBelow: 5 });
    const before = [session.client.change({ rate: 5 }), session.client.follow(camera, 100, 50)];
    session.client.subscribe({ ...subscription, viewport: camera.viewport(100, 50) });
    session.drain();
    const steady = session.client.follow(camera, 100, 50);
    camera.pan(-300, 0);
    const moved = session.client.follow(camera, 100, 50);
    const movedTo = session.drain()[0].subscribe.viewport;
    camera.zoom(0.4, 0, 0);
    const zoomed = session.client.follow(camera, 100, 50);
    const zoomedTo = session.drain()[0].subscribe.detail;
    const changed = session.client.change({ overlays: [], rate: 5 });
    const far = new Camera({ chunkSize: 16, tileSize: 10, minimumTileSize: 2, maximumTileSize: 40, chunksBelow: 5 });
    far.x = -9000;
    session.client.follow(far, 100, 50);
    session.drain();
    const clamped = session.client.follow(far, 100, 50);

    assert.deepEqual(before, [false, false]);
    assert.deepEqual([steady, moved, zoomed, changed, clamped], [false, true, true, true, false]);
    assert.deepEqual(movedTo, { x: 0, y: -16, width: 64, height: 48 });
    assert.equal(zoomedTo, Detail.Chunks);
    assert.deepEqual(session.client.subscription.overlays, []);
    assert.equal(session.client.subscription.rate, 5);
    assert.deepEqual(session.sent, []);
  });

  it("subscribes at no more than the server's maximum rate", () => {
    const session = connect();
    session.client.receive(text({ welcome: { ...server.welcome.welcome, maxRate: 5 } }));
    session.drain();
    session.client.subscribe(subscription);

    assert.deepEqual(session.drain(), [{ subscribe: { ...contract.client.subscribe.subscribe, rate: 5 } }]);
    assert.equal(session.client.subscription.rate, 5);
  });

  it("numbers inputs, keeps their outcomes and undoes the latest accepted one until its undo is answered", () => {
    const session = connect();
    session.client.subscribe(subscription);
    session.drain();
    const sequences = [
      session.client.place(place),
      session.client.placeLine({ type: "transit.road", fromX: 0, fromY: 0, toX: 5, toY: 3, routing: 1 }),
      session.client.placeArea({ type: "transit.road", x: 1, y: 1, width: 3, height: 2 }),
      session.client.demolish({ x: 2, y: 3, width: 2, height: 2 })
    ];
    session.client.receive(outcome(1, accepted));
    session.client.receive(outcome(2, server.inputPartial.inputOutcome));
    session.client.receive(outcome(3, rejected));
    const firstUndo = session.client.undo();
    session.client.receive(outcome(firstUndo, accepted));
    const secondUndo = session.client.undo();
    session.client.receive(outcome(secondUndo, rejected));
    const afterRejected = [...session.client.accepted];
    session.client.receive(outcome(secondUndo + 5, accepted));

    assert.deepEqual(sequences, [1, 2, 3, 4]);
    assert.deepEqual(
      session.drain().map((message) => [message.input.sequence, Object.keys(message.input.core)[0]]),
      [
        ["1", "place"],
        ["2", "placeLine"],
        ["3", "placeArea"],
        ["4", "demolish"],
        ["5", "undo"],
        ["6", "undo"]
      ]
    );
    assert.deepEqual([firstUndo, secondUndo, afterRejected], [5, 6, []]);
    assert.deepEqual([...session.client.pending.keys()], [4]);
    assert.deepEqual(session.client.outcomes, [
      { sequence: 5, action: { undo: { sequence: "2" } }, result: "accepted", reason: undefined, skipped: [] },
      { sequence: 6, action: { undo: { sequence: "1" } }, result: "rejected", reason: rejected.rejected.reason, skipped: [] },
      { sequence: 11, action: undefined, result: "accepted", reason: undefined, skipped: [] }
    ]);
    assert.equal(session.events.filter((kind) => kind === "inputOutcome").length, 6);
  });

  it("keeps at most the limit of undoable inputs and forgets them after a replay", () => {
    const session = connect();
    const placed = [1, 2, 3, 4].map(() => session.client.place(place));
    placed.forEach((sequence) => session.client.receive(outcome(sequence, accepted)));
    const kept = [...session.client.accepted];
    session.client.receive(text(server.controlCheckpoint));
    const checkpointed = [...session.client.accepted];
    session.client.receive(text(server.controlReplayed));

    assert.deepEqual([kept, checkpointed], [[2, 3, 4], [2, 3, 4]]);
    assert.deepEqual(session.client.accepted, []);
  });

  it("previews undoing the latest accepted input and probes again after every input outcome", () => {
    const session = connect();
    session.drain();
    const nothing = session.client.probeUndo();
    const placed = session.client.place(place);
    session.client.receive(outcome(placed, accepted));
    session.drain();
    const previewed = session.client.probeUndo();
    const undone = session.client.undo();
    const undoing = session.drain();
    session.client.receive(outcome(undone, accepted));
    const afterUndo = [session.drain(), session.client.probeOutcome];
    session.client.probe({ place });
    const again = session.client.place(place);
    session.client.receive(outcome(again, rejected));
    const afterPlace = session.drain();
    session.client.clearProbe();
    const later = session.client.place(place);
    session.client.receive(outcome(later, accepted));

    assert.deepEqual([nothing, placed, previewed, undone, again, later], [undefined, 1, 2, 2, 3, 4]);
    assert.deepEqual(undoing, [
      { probe: { sequence: "2", space: 0, action: { undo: { sequence: "1" } } } },
      { input: { sequence: "2", space: 0, core: { undo: { sequence: "1" } } } }
    ]);
    assert.deepEqual(afterUndo, [[], undefined]);
    assert.deepEqual(afterPlace, [
      { probe: { sequence: "4", space: 0, action: { place } } },
      { input: { sequence: "3", space: 0, core: { place } } },
      { probe: { sequence: "5", space: 0, action: { place } } }
    ]);
    assert.deepEqual(session.drain(), [{ input: { sequence: "4", space: 0, core: { place } } }]);
  });

  it("keeps the outcomes of partial inputs and module actions", () => {
    const session = connect();
    session.client.subscribe({ ...subscription, space: 1 });
    session.drain();
    const placed = session.client.place(place);
    const action = session.client.moduleAction({ kind: "transit.boost", body: "" });
    session.client.receive(outcome(placed, server.inputPartial.inputOutcome));
    session.client.receive(outcome(action, accepted));

    assert.deepEqual(session.drain()[1], {
      input: { ...contract.client.inputModuleWithoutTarget.input, sequence: String(action) }
    });
    assert.deepEqual(session.client.accepted, [placed]);
    assert.deepEqual(session.client.outcomes, [
      { sequence: 1, action: { place }, result: "partial", reason: undefined, skipped: [{ x: 4, y: 4 }] },
      { sequence: 2, action: { module: { kind: "transit.boost", body: "" } }, result: "accepted", reason: undefined, skipped: [] }
    ]);
  });

  it("keeps only the outcome of the latest probe", () => {
    const session = connect();
    session.drain();
    const first = session.client.probe({ place });
    const request = session.drain();
    const second = session.client.probe({ place });
    session.client.receive(text(server.probePlacing));
    const stale = session.client.probeOutcome;
    session.client.receive(text({ probeOutcome: { ...server.probeDemolishing.probeOutcome, sequence: "2" } }));
    const latest = session.client.probeOutcome;
    session.client.clearProbe();
    session.client.receive(text({ probeOutcome: { ...server.probeDemolishing.probeOutcome, sequence: "2" } }));

    assert.deepEqual([first, second], [1, 2]);
    assert.deepEqual(request, [contract.client.probe]);
    assert.equal(stale, undefined);
    assert.deepEqual(latest.demolishing.entities, [house]);
    assert.equal(session.client.probeOutcome, undefined);
    assert.deepEqual(session.events, ["welcome", "probeOutcome"]);
  });

  it("inspects and traces entities and leaves dropping their fields to the server", () => {
    const session = connect();
    const early = session.client.inspect([house, walker]);
    session.client.subscribe(subscription);
    session.client.receive(text(server.snapshotFull));
    session.drain();
    session.client.toggleInspected(house);
    const kept = [...session.client.replica.inspected.keys()];
    session.client.toggleInspected(house);
    session.client.trace([walker]);
    session.client.toggleTraced(walker);

    assert.equal(early, true);
    assert.deepEqual(kept, [house, walker]);
    assert.deepEqual(session.drain(), [
      { inspect: { entities: [walker] } },
      { inspect: { entities: [walker, house] } },
      contract.client.trace,
      { trace: { entities: [] } }
    ]);
    assert.deepEqual([...session.client.inspected], [walker, house]);
    assert.equal(session.client.traced.size, 0);
  });

  it("sends every loop control", () => {
    const session = connect();
    session.drain();
    const results = [
      session.client.pause(),
      session.client.resume(),
      session.client.step(5),
      session.client.speed(200),
      session.client.checkpoint(),
      session.client.replayFrom(10),
      session.client.checksums()
    ];

    assert.deepEqual(results, Array(7).fill(true));
    assert.deepEqual(
      session.drain(),
      ["pause", "resume", "step", "speed", "checkpoint", "replayFrom", "checksums"].map((name) => contract.client[name])
    );
  });

  it("steps at least one and at most the loop's limit of whole ticks", () => {
    const session = connect();
    session.drain();
    [0, 2.7, MaxSteps + 1].forEach((ticks) => session.client.step(ticks));

    assert.deepEqual(
      session.drain().map((message) => message.control.step.ticks),
      [1, 2, MaxSteps]
    );
    assert.equal(MaxSteps, 10000);
  });

  it("keeps trace events, perf, control outcomes and failures", () => {
    const session = connect();
    session.client.receive(text(server.traceEvents));
    session.client.receive(text(server.traceEvents));
    session.client.receive(text(server.perf));
    session.client.receive(text(server.controlChecksums));
    session.client.receive(text(server.failure));
    const open = session.client.closed;
    session.client.receive(text({ failure: { ...server.failure.failure, fatal: true } }));
    session.client.receive(text(server.failure));
    session.client.receive(text({ unknown: {} }));
    session.client.disconnected();

    assert.deepEqual(
      session.client.traces.map((event) => [event.tick, event.kind]),
      [
        [13, "TRACE_KIND_MESSAGE_IN"],
        [13, "TRACE_KIND_WAKE"],
        [13, "TRACE_KIND_MESSAGE_IN"]
      ]
    );
    assert.equal(session.client.perf.ticks, 2);
    assert.equal(session.client.controlOutcome.checksums.tick, "13");
    assert.deepEqual([open, session.client.closed], [false, true]);
    assert.deepEqual(session.events, [
      "welcome",
      "traceEvents",
      "traceEvents",
      "perf",
      "controlOutcome",
      "failure",
      "failure",
      "failure",
      "closed"
    ]);
  });

  it("offers nothing a capability is missing for", () => {
    const blind = connect([]);
    const observer = connect([Capability.Observe]);
    observer.client.subscribe(subscription);
    observer.drain();
    blind.drain();

    assert.deepEqual(
      [
        blind.client.subscribe(subscription),
        blind.client.change({ rate: 5 }),
        observer.client.place(place),
        observer.client.undo(),
        observer.client.moduleAction({ kind: "transit.boost", body: "" }),
        observer.client.probe({ place }),
        observer.client.probeUndo(),
        observer.client.inspect([house]),
        observer.client.trace([house]),
        observer.client.pause(),
        observer.client.checksums()
      ],
      [false, false, undefined, undefined, undefined, undefined, undefined, false, false, false, false]
    );
    assert.deepEqual([blind.sent, observer.sent], [[], []]);
    assert.deepEqual([blind.client.can(Capability.Observe), observer.client.can(Capability.Observe)], [false, true]);
  });
});
