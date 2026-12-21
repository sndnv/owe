import { describe, it } from "node:test";
import assert from "node:assert/strict";
import contract from "../contract/owe/contract/session-messages.json" with { type: "json" };
import * as protocol from "../../main/resources/owe/debug/protocol.js";

const place = { type: "transit.house", x: 2, y: 3, orientation: 1 };

describe("protocol", () => {
  it("builds every client message of the contract", () => {
    const built = {
      hello: protocol.hello("en"),
      subscribe: protocol.subscribe({
        space: 0,
        viewport: { x: -16, y: 0, width: 48, height: 32, extra: true },
        overlays: new Set(["transit.desirability"]),
        detail: protocol.Detail.Tiles,
        rate: 10
      }),
      ack: protocol.ack(13),
      inputPlace: protocol.input(1, 0, protocol.core.place(place)),
      inputPlaceInSlot: protocol.input(
        2,
        0,
        protocol.core.place({ type: "transit.house", x: 0, y: 0, slot: { parent: 4294967297, index: 2 } })
      ),
      inputDemolish: protocol.input(3, 0, protocol.core.demolish({ x: 2, y: 3, width: 2, height: 2 })),
      inputPlaceLine: protocol.input(
        4,
        0,
        protocol.core.placeLine({ type: "transit.road", fromX: 0, fromY: 0, toX: 5, toY: 3, routing: 1 })
      ),
      inputPlaceArea: protocol.input(5, 0, protocol.core.placeArea({ type: "transit.road", x: 1, y: 1, width: 3, height: 2 })),
      inputUndo: protocol.input(6, 0, protocol.core.undo(1)),
      inputModule: protocol.moduleInput(7, 0, { kind: "transit.boost", target: 4294967297, body: "AQID" }),
      inputModuleWithoutTarget: protocol.moduleInput(8, 1, { kind: "transit.boost", body: "" }),
      probe: protocol.probe(1, 0, protocol.core.place(place)),
      inspect: protocol.inspect(["4294967297", "8589934594"]),
      trace: protocol.trace(new Set(["8589934594"])),
      pause: protocol.control.pause(),
      resume: protocol.control.resume(),
      step: protocol.control.step(5),
      speed: protocol.control.speed(200),
      checkpoint: protocol.control.checkpoint(),
      replayFrom: protocol.control.replayFrom(10),
      checksums: protocol.control.checksums()
    };

    assert.deepEqual(Object.keys(built).sort(), Object.keys(contract.client).sort());
    for (const [name, message] of Object.entries(built)) {
      assert.deepEqual(JSON.parse(protocol.encode(message)), contract.client[name], name);
    }
  });

  it("decodes every server message of the contract into its kind and body", () => {
    for (const [name, message] of Object.entries(contract.server)) {
      const [kind] = Object.keys(message);

      assert.deepEqual(protocol.decode(JSON.stringify(message)), { kind, body: message[kind] }, name);
    }
  });

  it("names capabilities and levels of detail as the protocol does", () => {
    assert.deepEqual(Object.values(protocol.Capability).sort(), [...contract.server.welcome.welcome.capabilities].sort());
    assert.deepEqual(protocol.Detail, { Tiles: "DETAIL_KIND_TILES", Chunks: "DETAIL_KIND_CHUNKS" });
    assert.equal(Object.isFrozen(protocol.Capability) && Object.isFrozen(protocol.Detail), true);
  });

  it("names the absent entity as the server sends it", () => {
    const [house, , idle] = contract.server.snapshotFull.snapshot.upserts;
    const [wake] = contract.server.traceEvents.traceEvents.events;

    assert.deepEqual([house.placed.parent, idle.mobile.target, wake.other], Array(3).fill(protocol.NoEntity));
  });

  it("reads typed entity ids that the server accepts and nothing else", () => {
    const accepted = ["4294967297", " 0007 ", "0", "9223372034707292159"];
    const refused = ["", "abc", "1.5", "+1", "-1", "2147483648", "9223372036854775807", "9223372036854775808"];

    assert.deepEqual(
      accepted.map((text) => protocol.entityId(text)),
      ["4294967297", "7", "0", "9223372034707292159"]
    );
    assert.deepEqual(
      refused.map((text) => protocol.entityId(text)),
      refused.map(() => undefined)
    );
  });
});
