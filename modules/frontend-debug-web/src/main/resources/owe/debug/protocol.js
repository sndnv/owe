export const Capability = Object.freeze({
  Observe: "CAPABILITY_KIND_OBSERVE",
  Input: "CAPABILITY_KIND_INPUT",
  Control: "CAPABILITY_KIND_CONTROL",
  Debug: "CAPABILITY_KIND_DEBUG"
});

export const Detail = Object.freeze({
  Tiles: "DETAIL_KIND_TILES",
  Chunks: "DETAIL_KIND_CHUNKS"
});

export const NoEntity = "-1";

const MaxEntityId = (1n << 63n) - 1n;
const IndexLimit = 1n << 31n;

export function entityId(text) {
  const digits = text.trim();
  if (!/^\d+$/.test(digits)) {
    return undefined;
  }
  const value = BigInt(digits);
  return value <= MaxEntityId && BigInt.asUintN(32, value) < IndexLimit ? String(value) : undefined;
}

export function hello(language) {
  return { hello: { language } };
}

export function subscribe({ space, viewport, overlays, detail, rate }) {
  return {
    subscribe: {
      space,
      viewport: { x: viewport.x, y: viewport.y, width: viewport.width, height: viewport.height },
      overlays: [...overlays],
      detail,
      rate
    }
  };
}

export function ack(tick) {
  return { ack: { tick: String(tick) } };
}

export const core = Object.freeze({
  place({ type, x, y, orientation, slot }) {
    const place = { type, x, y };
    if (orientation !== undefined) {
      place.orientation = orientation;
    }
    if (slot !== undefined) {
      place.slot = { parent: String(slot.parent), index: slot.index };
    }
    return { place };
  },
  demolish({ x, y, width, height }) {
    return { demolish: { x, y, width, height } };
  },
  placeLine({ type, fromX, fromY, toX, toY, routing }) {
    return { placeLine: { type, fromX, fromY, toX, toY, routing } };
  },
  placeArea({ type, x, y, width, height }) {
    return { placeArea: { type, x, y, width, height } };
  },
  undo(sequence) {
    return { undo: { sequence: String(sequence) } };
  }
});

export function input(sequence, space, action) {
  return { input: { sequence: String(sequence), space, core: action } };
}

export function moduleInput(sequence, space, { kind, target, body }) {
  const payload = { kind, body };
  if (target !== undefined) {
    payload.target = String(target);
  }
  return { input: { sequence: String(sequence), space, module: payload } };
}

export function probe(sequence, space, action) {
  return { probe: { sequence: String(sequence), space, action } };
}

export function inspect(entities) {
  return { inspect: { entities: Array.from(entities, String) } };
}

export function trace(entities) {
  return { trace: { entities: Array.from(entities, String) } };
}

export const control = Object.freeze({
  pause() {
    return { control: { pause: {} } };
  },
  resume() {
    return { control: { resume: {} } };
  },
  step(ticks) {
    return { control: { step: { ticks } } };
  },
  speed(percent) {
    return { control: { speed: { percent } } };
  },
  checkpoint() {
    return { control: { checkpoint: {} } };
  },
  replayFrom(tick) {
    return { control: { replayFrom: { tick: String(tick) } } };
  },
  checksums() {
    return { control: { checksums: {} } };
  }
});

export function encode(message) {
  return JSON.stringify(message);
}

export function decode(text) {
  const message = JSON.parse(text);
  const [kind] = Object.keys(message);
  return { kind, body: message[kind] };
}
