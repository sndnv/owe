import { Detail, NoEntity } from "./protocol.js";
import { positionOf } from "./replica.js";

const TypeColors = ["#e6194b", "#3cb44b", "#ffe119", "#4363d8", "#f58231", "#911eb4", "#46f0f0", "#f032e6", "#bcf60c", "#fabebe", "#008080", "#e6beff"];

const OverlayColors = [
  [255, 120, 40],
  [60, 170, 255],
  [120, 230, 90],
  [230, 80, 220],
  [250, 220, 60],
  [80, 230, 210]
];

const Highlight = "#ffd54a";
const Preview = "rgba(120, 220, 110, 0.45)";
const Removal = "rgba(240, 90, 90, 0.5)";

function hashOf(text) {
  let hash = 0;
  for (const character of text) {
    hash = (hash * 31 + character.codePointAt(0)) | 0;
  }
  return Math.abs(hash);
}

export function colorOf(name) {
  return TypeColors[hashOf(name) % TypeColors.length];
}

function rangeOf(values) {
  let minimum = Infinity;
  let maximum = -Infinity;
  for (const value of values) {
    minimum = Math.min(minimum, value);
    maximum = Math.max(maximum, value);
  }
  return minimum <= maximum ? { minimum, maximum } : { minimum: 0, maximum: 0 };
}

function normalized(value, range) {
  return range.maximum > range.minimum ? (value - range.minimum) / (range.maximum - range.minimum) : 0;
}

function weightOf(value, range) {
  if (typeof value === "boolean") {
    return value ? 1 : 0;
  }
  if (typeof value === "string") {
    return value === NoEntity ? 0 : 1;
  }
  return range.maximum > range.minimum ? normalized(value, range) : value === 0 ? 0 : 1;
}

export class Renderer {
  constructor(canvas) {
    this.canvas = canvas;
    this.context = canvas.getContext("2d");
    this.images = new Map();
    this.ranges = { heights: { minimum: 0, maximum: 0 }, layers: new Map() };
    this.measured = { replica: undefined, tick: undefined };
  }

  resize(width, height, ratio) {
    this.canvas.width = Math.round(width * ratio);
    this.canvas.height = Math.round(height * ratio);
    this.width = width;
    this.height = height;
    this.ratio = ratio;
  }

  draw({ client, camera, view, now }) {
    const context = this.context;
    context.setTransform(this.ratio, 0, 0, this.ratio, 0, 0);
    context.fillStyle = "#0d0e12";
    context.fillRect(0, 0, this.width, this.height);
    const replica = client.replica;
    if (replica === undefined || !replica.started) {
      return;
    }
    const tick = replica.estimate(now, Number(client.welcome.tickNanos));
    const overlays = client.subscription.overlays;
    if (client.subscription.detail === Detail.Chunks) {
      this.#summaries(replica, camera);
    } else {
      this.#measure(replica, overlays);
      this.#chunks(replica, camera, overlays);
      this.#grid(replica, camera);
      this.#placed(client, camera);
      this.#walkers(client, camera, tick);
    }
    this.#bounds(replica, camera);
    this.#probe(client, camera, tick);
    this.#tools(camera, view);
  }

  #measure(replica, overlays) {
    if (this.measured.replica === replica && this.measured.tick === replica.tick) {
      return;
    }
    if (this.measured.replica !== replica) {
      this.images.clear();
    }
    this.measured = { replica, tick: replica.tick };
    const chunks = [...replica.chunks.values()];
    this.ranges = {
      heights: rangeOf(chunks.flatMap((chunk) => chunk.heights)),
      layers: new Map(
        overlays.map((name) => [
          name,
          rangeOf(
            chunks.flatMap((chunk) => chunk.layers.get(name) ?? []).filter((value) => typeof value === "number")
          )
        ])
      )
    };
  }

  #chunks(replica, camera, overlays) {
    const context = this.context;
    const signature = JSON.stringify([this.ranges.heights, overlays, [...this.ranges.layers]]);
    context.imageSmoothingEnabled = false;
    for (const chunk of replica.chunks.values()) {
      const corner = camera.toScreen(chunk.left, chunk.top);
      const width = chunk.width * camera.tileSize;
      const height = chunk.height * camera.tileSize;
      if (corner.x + width >= 0 && corner.y + height >= 0 && corner.x <= this.width && corner.y <= this.height) {
        context.drawImage(this.#imageOf(chunk, overlays, signature), corner.x, corner.y, width, height);
      }
    }
  }

  #imageOf(chunk, overlays, signature) {
    const key = `${chunk.x},${chunk.y}`;
    const cached = this.images.get(key);
    if (cached !== undefined && cached.version === chunk.version && cached.signature === signature) {
      return cached.canvas;
    }
    const canvas = document.createElement("canvas");
    canvas.width = chunk.width;
    canvas.height = chunk.height;
    const context = canvas.getContext("2d");
    const image = context.createImageData(chunk.width, chunk.height);
    chunk.heights.forEach((height, index) => {
      let color = Array(3).fill(30 + 150 * normalized(height, this.ranges.heights));
      overlays.forEach((name, layer) => {
        const values = chunk.layers.get(name);
        const weight = values === undefined ? 0 : weightOf(values[index], this.ranges.layers.get(name));
        const tint = typeof values?.[index] === "string" && values[index] !== NoEntity ? this.#entityTint(values[index]) : OverlayColors[layer % OverlayColors.length];
        color = color.map((channel, position) => channel + (tint[position] - channel) * 0.65 * weight);
      });
      image.data.set([...color.map(Math.round), 255], index * 4);
    });
    context.putImageData(image, 0, 0);
    this.images.set(key, { version: chunk.version, signature, canvas });
    return canvas;
  }

  #entityTint(id) {
    const hash = hashOf(id);
    return [80 + (hash % 176), 80 + ((hash >> 8) % 176), 80 + ((hash >> 16) % 176)];
  }

  #grid(replica, camera) {
    if (camera.tileSize < 12) {
      return;
    }
    const context = this.context;
    const area = camera.visible(this.width, this.height);
    const left = Math.max(0, area.x);
    const top = Math.max(0, area.y);
    const right = Math.min(replica.width, area.x + area.width);
    const bottom = Math.min(replica.height, area.y + area.height);
    context.strokeStyle = "rgba(255, 255, 255, 0.06)";
    context.lineWidth = 1;
    context.beginPath();
    for (let x = left; x <= right; x += 1) {
      const from = camera.toScreen(x, top);
      const to = camera.toScreen(x, bottom);
      context.moveTo(from.x, from.y);
      context.lineTo(to.x, to.y);
    }
    for (let y = top; y <= bottom; y += 1) {
      const from = camera.toScreen(left, y);
      const to = camera.toScreen(right, y);
      context.moveTo(from.x, from.y);
      context.lineTo(to.x, to.y);
    }
    context.stroke();
  }

  #footprint(tiles, camera, fill, stroke) {
    const context = this.context;
    const size = camera.tileSize;
    if (fill !== undefined) {
      context.fillStyle = fill;
      for (const tile of tiles) {
        const corner = camera.toScreen(tile.x, tile.y);
        context.fillRect(corner.x, corner.y, size, size);
      }
    }
    if (stroke !== undefined && tiles.length > 0) {
      const left = Math.min(...tiles.map((tile) => tile.x));
      const top = Math.min(...tiles.map((tile) => tile.y));
      const right = Math.max(...tiles.map((tile) => tile.x)) + 1;
      const bottom = Math.max(...tiles.map((tile) => tile.y)) + 1;
      const corner = camera.toScreen(left, top);
      context.strokeStyle = stroke;
      context.lineWidth = 2;
      context.strokeRect(corner.x + 1, corner.y + 1, (right - left) * size - 2, (bottom - top) * size - 2);
    }
  }

  #placed(client, camera) {
    const context = this.context;
    context.globalAlpha = 0.55;
    for (const record of client.replica.entities.values()) {
      if (record.placed !== undefined) {
        this.#footprint(record.placed.footprint, camera, colorOf(record.type), undefined);
      }
    }
    context.globalAlpha = 1;
    for (const record of client.replica.entities.values()) {
      if (record.placed !== undefined) {
        const inspected = client.inspected.has(record.id);
        this.#footprint(record.placed.footprint, camera, undefined, inspected ? Highlight : colorOf(record.type));
      }
    }
  }

  #walkers(client, camera, tick) {
    const context = this.context;
    const radius = Math.max(2, camera.tileSize * 0.3);
    for (const record of client.replica.entities.values()) {
      if (record.mobile !== undefined) {
        const position = positionOf(record.mobile, tick);
        const center = camera.toScreen(position.x + 0.5, position.y + 0.5);
        context.fillStyle = colorOf(record.type);
        context.beginPath();
        context.arc(center.x, center.y, radius, 0, Math.PI * 2);
        context.fill();
        if (client.inspected.has(record.id) || client.traced.has(record.id)) {
          context.strokeStyle = client.traced.has(record.id) ? "#ffffff" : Highlight;
          context.lineWidth = 2;
          context.beginPath();
          context.arc(center.x, center.y, radius + 3, 0, Math.PI * 2);
          context.stroke();
        }
      }
    }
  }

  #summaries(replica, camera) {
    const context = this.context;
    const size = replica.chunkSize;
    const summaries = [...replica.summaries.values()];
    const busiest = summaries.reduce((most, summary) => Math.max(most, summary.placed + summary.walkers), 1);
    for (const summary of summaries) {
      const left = summary.x * size;
      const top = summary.y * size;
      const corner = camera.toScreen(left, top);
      const width = Math.min(size, replica.width - left) * camera.tileSize;
      const height = Math.min(size, replica.height - top) * camera.tileSize;
      context.fillStyle = `rgba(110, 168, 254, ${0.1 + (0.8 * (summary.placed + summary.walkers)) / busiest})`;
      context.fillRect(corner.x, corner.y, width, height);
      context.strokeStyle = "rgba(255, 255, 255, 0.1)";
      context.strokeRect(corner.x, corner.y, width, height);
      if (width >= 44) {
        context.fillStyle = "#ffffff";
        context.font = "11px system-ui";
        context.fillText(`${summary.placed} / ${summary.walkers}`, corner.x + 4, corner.y + 14);
      }
    }
  }

  #bounds(replica, camera) {
    const corner = camera.toScreen(0, 0);
    this.context.strokeStyle = "rgba(255, 255, 255, 0.35)";
    this.context.lineWidth = 1;
    this.context.strokeRect(corner.x, corner.y, replica.width * camera.tileSize, replica.height * camera.tileSize);
  }

  #probe(client, camera, tick) {
    const outcome = client.probeOutcome;
    if (outcome === undefined) {
      return;
    }
    const entity = (id, fill) => {
      const record = client.replica.entities.get(String(id));
      if (record !== undefined && record.placed !== undefined) {
        this.#footprint(record.placed.footprint, camera, fill, "#ffffff");
      } else if (record !== undefined) {
        const position = positionOf(record.mobile, tick);
        this.#footprint([{ x: Math.round(position.x), y: Math.round(position.y) }], camera, fill, "#ffffff");
      }
    };
    if (outcome.placing !== undefined) {
      outcome.placing.placements.forEach((candidate) => this.#footprint(candidate.footprint, camera, Preview, "#ffffff"));
      outcome.placing.skipped.forEach((skipped) => this.#footprint([skipped.tile], camera, Removal, undefined));
    } else if (outcome.demolishing !== undefined) {
      outcome.demolishing.entities.forEach((id) => entity(id, Removal));
    } else if (outcome.undoing !== undefined) {
      outcome.undoing.removing.forEach((id) => entity(id, Removal));
      outcome.undoing.restoring.forEach((candidate) => this.#footprint(candidate.footprint, camera, Preview, "#ffffff"));
    }
  }

  #tools(camera, view) {
    const context = this.context;
    if (view.drag !== undefined) {
      const area = view.dragArea();
      const corner = camera.toScreen(area.x, area.y);
      context.setLineDash([6, 4]);
      context.strokeStyle = "#ffffff";
      context.lineWidth = 1;
      context.strokeRect(corner.x, corner.y, area.width * camera.tileSize, area.height * camera.tileSize);
      context.setLineDash([]);
    } else if (view.hover !== undefined) {
      const corner = camera.toScreen(view.hover.x, view.hover.y);
      context.strokeStyle = "rgba(255, 255, 255, 0.8)";
      context.lineWidth = 1;
      context.strokeRect(corner.x, corner.y, camera.tileSize, camera.tileSize);
    }
  }
}
