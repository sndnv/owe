import { describe, it } from "node:test";
import assert from "node:assert/strict";
import contract from "../contract/owe/contract/session-messages.json" with { type: "json" };
import { Replica, chunkKey, positionOf } from "../../main/resources/owe/debug/replica.js";

const full = contract.server.snapshotFull.snapshot;
const delta = contract.server.snapshotDelta.snapshot;
const summaries = contract.server.snapshotSummaries.snapshot;
const house = "4294967297";
const walker = "8589934594";
const idle = "12884901891";

function replica() {
  return new Replica({ chunkSize: 16, width: 20, height: 18 });
}

function applied(...snapshots) {
  const result = replica();
  snapshots.forEach((snapshot, index) => assert.equal(result.apply(snapshot, 100 * (index + 1)), true));
  return result;
}

describe("replica", () => {
  it("starts empty and applies a full snapshot", () => {
    const empty = replica();
    const result = applied(full);

    assert.equal(empty.started, false);
    assert.equal(result.started, true);
    assert.equal(result.tick, 12);
    assert.equal(result.receivedAt, 100);
    assert.deepEqual(result.loop, full.loop);
    assert.deepEqual(result.hud, full.hud);
    assert.deepEqual([...result.entities.keys()], [house, walker, idle]);
    assert.deepEqual([...result.inspected.keys()], [house, walker]);
    assert.deepEqual([...result.chunks.keys()], [chunkKey(1, 1)]);
    assert.deepEqual(result.chunks.get("1,1").version, 7);
  });

  it("reads heights and overlays of partial chunks at the map edge", () => {
    const result = applied(full);

    assert.deepEqual(
      [
        [16, 16],
        [19, 16],
        [16, 17],
        [19, 17]
      ].map(([x, y]) => result.heightAt(x, y)),
      [0, 2, 0, 3]
    );
    assert.equal(result.layerAt("transit.desirability", 17, 16), 4);
    assert.equal(result.layerAt("transit.desirability", 18, 17), -1);
    assert.equal(result.layerAt("transit.flooded", 18, 16), true);
    assert.equal(result.layerAt("transit.owner", 18, 16), house);
    assert.equal(result.layerAt("transit.elsewhere", 18, 16), undefined);
    assert.deepEqual(
      [
        [20, 16],
        [16, 18],
        [-1, 16],
        [16, -1],
        [3, 3]
      ].map(([x, y]) => [result.heightAt(x, y), result.layerAt("transit.desirability", x, y)]),
      Array(5).fill([undefined, undefined])
    );
  });

  it("keeps the values of every layer kind", () => {
    const layer = (name, kind, values) => ({ name, kind, ints: [], longs: [], booleans: [], ...values });
    const result = applied({
      ...full,
      chunks: [
        {
          ...full.chunks[0],
          layers: [
            layer("int", "COLUMN_KIND_INT", { ints: [1, 2, 3, 4, 5, 6, 7, 8] }),
            layer("fixed", "COLUMN_KIND_FIXED", { ints: [65536, 0, 0, 0, 0, 0, 0, 0] }),
            layer("long", "COLUMN_KIND_LONG", { longs: ["123456789012", "0", "0", "0", "0", "0", "0", "0"] }),
            layer("tick", "COLUMN_KIND_TICK", { longs: ["9", "0", "0", "0", "0", "0", "0", "0"] }),
            layer("owner", "COLUMN_KIND_ENTITY_ID", { longs: ["8589934594", "0", "0", "0", "0", "0", "0", "0"] }),
            layer("flag", "COLUMN_KIND_BOOLEAN", { booleans: [true, false, false, false, false, false, false, false] })
          ]
        }
      ]
    });

    assert.deepEqual(
      ["int", "fixed", "long", "tick", "owner", "flag"].map((name) => result.layerAt(name, 16, 16)),
      [1, 65536, 123456789012, 9, walker, true]
    );
  });

  it("applies deltas against the last tick and refuses others", () => {
    const result = applied(full, delta);
    const fresh = replica();

    assert.equal(result.tick, 13);
    assert.deepEqual([...result.entities.keys()], [house, walker]);
    assert.equal(result.entities.get(walker).mobile.location.x, 6);
    assert.equal(result.chunks.get("1,1").version, 8);
    assert.equal(result.layerAt("transit.desirability", 16, 16), 6);
    assert.deepEqual([...result.inspected.keys()], [house]);
    assert.equal(result.inspected.get(house).fields[0].raw, "4");
    assert.deepEqual(result.hud, delta.hud);
    assert.equal(result.apply({ ...delta, tick: "14", baseTick: "12" }, 300), false);
    assert.equal(result.tick, 13);
    assert.equal(fresh.apply(delta, 100), false);
    assert.equal(fresh.started, false);
  });

  it("drops the fields of removed entities and of entities no longer inspected", () => {
    const removed = applied(full, { ...delta, upserts: [], inspected: [], uninspected: [], removals: [house] });
    const uninspected = applied(full, { ...delta, upserts: [], inspected: [], uninspected: [house, walker], removals: [] });

    assert.deepEqual([...removed.entities.keys()], [walker, idle]);
    assert.deepEqual([...removed.inspected.keys()], [walker]);
    assert.deepEqual([...uninspected.entities.keys()], [house, walker, idle]);
    assert.equal(uninspected.inspected.size, 0);
  });

  it("replaces everything with a full snapshot of chunk summaries", () => {
    const result = applied(full, summaries);

    assert.equal(result.entities.size, 0);
    assert.equal(result.chunks.size, 0);
    assert.equal(result.inspected.size, 0);
    assert.deepEqual([...result.summaries.values()], summaries.summaries);
    assert.deepEqual(result.summaries.get("0,0"), { x: 0, y: 0, placed: 3, walkers: 2 });
  });

  it("estimates the current tick from the loop state", () => {
    const paused = applied(full);
    const running = applied(full, delta);

    assert.equal(paused.estimate(10000, 100000000), 12);
    assert.equal(running.estimate(250, 100000000), 14);
    assert.equal(running.estimate(10000, 100000000), 33);
    assert.equal(running.estimate(0, 100000000), 13);
  });

  it("places walkers along their segments", () => {
    const moving = full.upserts[1].mobile;
    const standing = full.upserts[2].mobile;
    const climbing = delta.upserts[0].mobile;
    const instant = { ...moving, segment: { ...moving.segment, end: moving.segment.start } };

    assert.deepEqual(positionOf(standing, 20), { layer: "transit.road", x: 17, y: 16 });
    assert.deepEqual(positionOf(moving, 10), { layer: "transit.road", x: 5, y: 6 });
    assert.deepEqual(positionOf(moving, 13), { layer: "transit.road", x: 5.25, y: 6 });
    assert.deepEqual(positionOf(climbing, 19), { layer: "transit.road", x: 6.75, y: 6 });
    assert.deepEqual(positionOf(climbing, 20), { layer: "transit.wall", x: 7, y: 6 });
    assert.deepEqual(positionOf(climbing, 30), { layer: "transit.wall", x: 7, y: 6 });
    assert.deepEqual(positionOf(instant, 12), { layer: "transit.road", x: 6, y: 6 });
  });

  it("finds walkers before buildings on a tile", () => {
    const result = applied(full);
    result.entities.set("1", { id: "1", type: "transit.walker", mobile: { location: { layer: "transit.road", x: 3, y: 4 } } });

    assert.equal(result.entityAt(5, 6, 12), walker);
    assert.equal(result.entityAt(6, 6, 14.5), walker);
    assert.equal(result.entityAt(3, 4, 12), "1");
    assert.equal(result.entityAt(2, 3, 12), house);
    assert.equal(result.entityAt(10, 10, 12), undefined);
  });
});
