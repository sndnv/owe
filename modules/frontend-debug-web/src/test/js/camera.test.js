import { describe, it } from "node:test";
import assert from "node:assert/strict";
import { Camera, MaximumExtent } from "../../main/resources/owe/debug/camera.js";
import { Detail } from "../../main/resources/owe/debug/protocol.js";

function camera() {
  return new Camera({ chunkSize: 16, tileSize: 10, minimumTileSize: 2, maximumTileSize: 40, chunksBelow: 5 });
}

describe("camera", () => {
  it("converts between screen positions and tiles", () => {
    const result = camera();
    result.pan(-25, 15);

    assert.deepEqual([result.x, result.y], [2.5, -1.5]);
    assert.deepEqual(result.toTile(0, 0), { x: 2, y: -2 });
    assert.deepEqual(result.toTile(14, 26), { x: 3, y: 1 });
    assert.deepEqual(result.toScreen(3, 1), { x: 5, y: 25 });
  });

  it("zooms around a screen position within its limits", () => {
    const result = camera();
    const anchor = result.toTile(55, 35);
    result.zoom(2, 55, 35);
    const zoomed = result.toTile(55, 35);
    result.zoom(100, 0, 0);
    const largest = result.tileSize;
    result.zoom(0.0001, 0, 0);

    assert.deepEqual(zoomed, anchor);
    assert.equal(largest, 40);
    assert.equal(result.tileSize, 2);
  });

  it("centers on a tile", () => {
    const result = camera();
    result.center(50, 20, 200, 100);

    assert.deepEqual([result.x, result.y], [40, 15]);
  });

  it("reports the visible tiles and the level of detail", () => {
    const result = camera();
    result.pan(-25, 15);
    const near = result.detail();
    result.zoom(0.4, 0, 0);

    assert.deepEqual(camera().visible(100, 50), { x: 0, y: 0, width: 10, height: 5 });
    assert.equal(near, Detail.Tiles);
    assert.equal(result.detail(), Detail.Chunks);
  });

  it("subscribes to the visible tiles with a chunk of margin, within the protocol's limits", () => {
    const result = camera();
    result.pan(-25, 15);
    const near = result.viewport(100, 50);
    const far = camera();
    far.x = -5000;
    far.y = 5000;
    far.tileSize = 0.5;

    assert.deepEqual(near, { x: -16, y: -32, width: 48, height: 64 });
    assert.deepEqual(far.viewport(100, 50), { x: -MaximumExtent, y: MaximumExtent, width: 1, height: 1024 });
    assert.deepEqual(camera().viewport(100000, 100000), { x: -16, y: -16, width: MaximumExtent, height: MaximumExtent });
  });

  it("tells whether a viewport still covers the visible tiles", () => {
    const result = camera();
    const viewport = { x: 0, y: 0, width: 10, height: 5 };
    const moved = (deltaX, deltaY) => {
      const shifted = camera();
      shifted.pan(deltaX, deltaY);
      return shifted.covers(viewport, 100, 50);
    };

    assert.equal(result.covers(viewport, 100, 50), true);
    assert.deepEqual([moved(1, 0), moved(0, 1), moved(-1, 0), moved(0, -1)], [false, false, false, false]);
  });
});
