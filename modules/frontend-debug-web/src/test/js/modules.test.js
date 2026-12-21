import { it } from "node:test";
import assert from "node:assert/strict";
import * as camera from "../../main/resources/owe/debug/camera.js";
import * as client from "../../main/resources/owe/debug/client.js";
import * as protocol from "../../main/resources/owe/debug/protocol.js";
import * as replica from "../../main/resources/owe/debug/replica.js";

it("loads every module the coverage gate measures, so that none goes unmeasured", () => {
  assert.deepEqual(
    [camera, client, protocol, replica].map((module) => Object.keys(module).length > 0),
    [true, true, true, true]
  );
});
