import { Detail } from "./protocol.js";

export const MaximumExtent = 4096;

function clamp(value, minimum, maximum) {
  return Math.min(maximum, Math.max(minimum, value));
}

export class Camera {
  constructor({ chunkSize, tileSize, minimumTileSize, maximumTileSize, chunksBelow }) {
    this.chunkSize = chunkSize;
    this.tileSize = tileSize;
    this.minimumTileSize = minimumTileSize;
    this.maximumTileSize = maximumTileSize;
    this.chunksBelow = chunksBelow;
    this.x = 0;
    this.y = 0;
  }

  toTile(screenX, screenY) {
    return { x: Math.floor(this.x + screenX / this.tileSize), y: Math.floor(this.y + screenY / this.tileSize) };
  }

  toScreen(tileX, tileY) {
    return { x: (tileX - this.x) * this.tileSize, y: (tileY - this.y) * this.tileSize };
  }

  pan(deltaX, deltaY) {
    this.x -= deltaX / this.tileSize;
    this.y -= deltaY / this.tileSize;
  }

  zoom(factor, screenX, screenY) {
    const anchorX = this.x + screenX / this.tileSize;
    const anchorY = this.y + screenY / this.tileSize;
    this.tileSize = clamp(this.tileSize * factor, this.minimumTileSize, this.maximumTileSize);
    this.x = anchorX - screenX / this.tileSize;
    this.y = anchorY - screenY / this.tileSize;
  }

  center(tileX, tileY, width, height) {
    this.x = tileX - width / (2 * this.tileSize);
    this.y = tileY - height / (2 * this.tileSize);
  }

  visible(width, height) {
    const left = Math.floor(this.x);
    const top = Math.floor(this.y);
    return {
      x: left,
      y: top,
      width: Math.ceil(this.x + width / this.tileSize) - left,
      height: Math.ceil(this.y + height / this.tileSize) - top
    };
  }

  detail() {
    return this.tileSize >= this.chunksBelow ? Detail.Tiles : Detail.Chunks;
  }

  viewport(width, height) {
    const area = this.visible(width, height);
    const size = this.chunkSize;
    const left = clamp((Math.floor(area.x / size) - 1) * size, -MaximumExtent, MaximumExtent);
    const top = clamp((Math.floor(area.y / size) - 1) * size, -MaximumExtent, MaximumExtent);
    const right = (Math.ceil((area.x + area.width) / size) + 1) * size;
    const bottom = (Math.ceil((area.y + area.height) / size) + 1) * size;
    return {
      x: left,
      y: top,
      width: clamp(right - left, 1, MaximumExtent),
      height: clamp(bottom - top, 1, MaximumExtent)
    };
  }

  covers(viewport, width, height) {
    const area = this.visible(width, height);
    return (
      area.x >= viewport.x &&
      area.y >= viewport.y &&
      area.x + area.width <= viewport.x + viewport.width &&
      area.y + area.height <= viewport.y + viewport.height
    );
  }
}
