const MaximumLead = 1000;

const NumberKinds = new Set(["COLUMN_KIND_LONG", "COLUMN_KIND_TICK"]);

export function chunkKey(x, y) {
  return `${x},${y}`;
}

export function positionOf(mobile, tick) {
  const segment = mobile.segment;
  if (segment === undefined) {
    return { layer: mobile.location.layer, x: mobile.location.x, y: mobile.location.y };
  }
  const start = Number(segment.start);
  const end = Number(segment.end);
  const progress = end > start ? Math.min(1, Math.max(0, (tick - start) / (end - start))) : 1;
  return {
    layer: progress < 1 ? segment.from.layer : segment.to.layer,
    x: segment.from.x + (segment.to.x - segment.from.x) * progress,
    y: segment.from.y + (segment.to.y - segment.from.y) * progress
  };
}

function valuesOf(layer) {
  if (layer.kind === "COLUMN_KIND_BOOLEAN") {
    return layer.booleans;
  }
  if (layer.kind === "COLUMN_KIND_ENTITY_ID") {
    return layer.longs;
  }
  return NumberKinds.has(layer.kind) ? layer.longs.map(Number) : layer.ints;
}

export class Replica {
  constructor({ chunkSize, width, height }) {
    this.chunkSize = chunkSize;
    this.width = width;
    this.height = height;
    this.tick = undefined;
    this.receivedAt = 0;
    this.loop = undefined;
    this.hud = [];
    this.entities = new Map();
    this.chunks = new Map();
    this.summaries = new Map();
    this.inspected = new Map();
  }

  get started() {
    return this.tick !== undefined;
  }

  apply(snapshot, now) {
    if (snapshot.full) {
      this.entities.clear();
      this.chunks.clear();
      this.summaries.clear();
      this.inspected.clear();
    } else if (Number(snapshot.baseTick) !== this.tick) {
      return false;
    }
    for (const record of snapshot.upserts) {
      this.entities.set(record.id, record);
    }
    for (const id of snapshot.removals) {
      this.entities.delete(id);
      this.inspected.delete(id);
    }
    for (const id of snapshot.uninspected) {
      this.inspected.delete(id);
    }
    for (const chunk of snapshot.chunks) {
      this.chunks.set(chunkKey(chunk.x, chunk.y), this.#chunk(chunk));
    }
    for (const summary of snapshot.summaries) {
      this.summaries.set(chunkKey(summary.x, summary.y), summary);
    }
    for (const entity of snapshot.inspected) {
      this.inspected.set(entity.id, entity);
    }
    this.hud = snapshot.hud;
    this.loop = snapshot.loop;
    this.tick = Number(snapshot.tick);
    this.receivedAt = now;
    return true;
  }

  estimate(now, tickNanos) {
    if (this.loop.paused) {
      return this.tick;
    }
    const elapsed = Math.min(Math.max(0, now - this.receivedAt), MaximumLead);
    return this.tick + (elapsed * 1000000 * this.loop.speed) / (100 * tickNanos);
  }

  heightAt(x, y) {
    const found = this.#locate(x, y);
    return found === undefined ? undefined : found.chunk.heights[found.index];
  }

  layerAt(name, x, y) {
    const found = this.#locate(x, y);
    const values = found === undefined ? undefined : found.chunk.layers.get(name);
    return values === undefined ? undefined : values[found.index];
  }

  entityAt(x, y, tick) {
    for (const record of this.entities.values()) {
      if (record.mobile !== undefined) {
        const position = positionOf(record.mobile, tick);
        if (Math.round(position.x) === x && Math.round(position.y) === y) {
          return record.id;
        }
      }
    }
    for (const record of this.entities.values()) {
      if (record.placed !== undefined && record.placed.footprint.some((tile) => tile.x === x && tile.y === y)) {
        return record.id;
      }
    }
    return undefined;
  }

  #chunk(chunk) {
    const left = chunk.x * this.chunkSize;
    const top = chunk.y * this.chunkSize;
    return {
      x: chunk.x,
      y: chunk.y,
      left,
      top,
      width: Math.min(this.chunkSize, this.width - left),
      height: Math.min(this.chunkSize, this.height - top),
      version: Number(chunk.version),
      heights: chunk.heights,
      layers: new Map(chunk.layers.map((layer) => [layer.name, valuesOf(layer)]))
    };
  }

  #locate(x, y) {
    if (x < 0 || y < 0 || x >= this.width || y >= this.height) {
      return undefined;
    }
    const chunk = this.chunks.get(chunkKey(Math.floor(x / this.chunkSize), Math.floor(y / this.chunkSize)));
    return chunk === undefined ? undefined : { chunk, index: (y - chunk.top) * chunk.width + (x - chunk.left) };
  }
}
