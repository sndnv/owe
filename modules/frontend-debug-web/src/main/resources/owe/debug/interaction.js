import { core } from "./protocol.js";
import { editing } from "./dom.js";

export const Tool = Object.freeze({
  Inspect: "inspect",
  Place: "place",
  Demolish: "demolish"
});

const ZoomStep = 1.2;
const PanStep = 64;

export class View {
  constructor() {
    this.tool = Tool.Inspect;
    this.placeType = undefined;
    this.orientation = 0;
    this.hover = undefined;
    this.drag = undefined;
  }

  dragArea() {
    return {
      x: Math.min(this.drag.from.x, this.drag.to.x),
      y: Math.min(this.drag.from.y, this.drag.to.y),
      width: Math.abs(this.drag.to.x - this.drag.from.x) + 1,
      height: Math.abs(this.drag.to.y - this.drag.from.y) + 1
    };
  }

  placement(tile) {
    return { type: this.placeType, x: tile.x, y: tile.y, orientation: this.orientation };
  }
}

function describe(client, tile, now) {
  const replica = client.replica;
  const lines = [`tile ${tile.x}, ${tile.y}`];
  if (replica === undefined || !replica.started) {
    return lines.join("\n");
  }
  const height = replica.heightAt(tile.x, tile.y);
  if (height !== undefined) {
    lines.push(`height ${height}`);
  }
  for (const name of client.subscription.overlays) {
    const value = replica.layerAt(name, tile.x, tile.y);
    if (value !== undefined) {
      lines.push(`${name} ${value}`);
    }
  }
  const id = replica.entityAt(tile.x, tile.y, replica.estimate(now, Number(client.welcome.tickNanos)));
  if (id !== undefined) {
    lines.push(`${replica.entities.get(id).type} #${id}`);
  }
  const skipped = client.probeOutcome?.placing?.skipped ?? [];
  for (const entry of skipped.filter((candidate) => candidate.tile.x === tile.x && candidate.tile.y === tile.y)) {
    lines.push(entry.reason.text);
  }
  return lines.join("\n");
}

export function attachInteraction({ canvas, tooltip, client, camera, view, changed, now }) {
  let panning = undefined;
  const tileAt = (event) => camera.toTile(event.offsetX, event.offsetY);
  const probeHover = () => {
    if (view.tool === Tool.Place && view.placeType !== undefined && view.hover !== undefined) {
      client.probe(core.place(view.placement(view.hover)));
    }
  };
  const showTooltip = (event) => {
    tooltip.hidden = false;
    tooltip.textContent = describe(client, view.hover, now());
    tooltip.style.left = `${event.offsetX + 16}px`;
    tooltip.style.top = `${event.offsetY + 16}px`;
  };
  const inspectAt = (tile) => {
    const replica = client.replica;
    if (replica !== undefined && replica.started) {
      const id = replica.entityAt(tile.x, tile.y, replica.estimate(now(), Number(client.welcome.tickNanos)));
      if (id !== undefined) {
        client.toggleInspected(id);
      }
    }
  };

  canvas.addEventListener("contextmenu", (event) => event.preventDefault());

  canvas.addEventListener("pointerdown", (event) => {
    canvas.setPointerCapture(event.pointerId);
    if (event.button !== 0 || event.shiftKey) {
      panning = { x: event.clientX, y: event.clientY };
      return;
    }
    const tile = tileAt(event);
    if (view.tool === Tool.Inspect) {
      inspectAt(tile);
    } else if (view.tool === Tool.Place && view.placeType !== undefined) {
      client.place(view.placement(tile));
    } else if (view.tool === Tool.Demolish) {
      view.drag = { from: tile, to: tile };
      client.probe(core.demolish(view.dragArea()));
    }
  });

  canvas.addEventListener("pointermove", (event) => {
    if (panning !== undefined) {
      camera.pan(event.clientX - panning.x, event.clientY - panning.y);
      panning = { x: event.clientX, y: event.clientY };
      changed();
      return;
    }
    const tile = tileAt(event);
    if (view.hover === undefined || view.hover.x !== tile.x || view.hover.y !== tile.y) {
      view.hover = tile;
      if (view.drag !== undefined) {
        view.drag.to = tile;
        client.probe(core.demolish(view.dragArea()));
      } else {
        probeHover();
      }
    }
    showTooltip(event);
  });

  canvas.addEventListener("pointerup", () => {
    if (panning !== undefined) {
      panning = undefined;
    } else if (view.drag !== undefined) {
      client.demolish(view.dragArea());
      view.drag = undefined;
      client.clearProbe();
    }
  });

  canvas.addEventListener("pointerleave", () => {
    view.hover = undefined;
    tooltip.hidden = true;
    if (view.drag === undefined) {
      client.clearProbe();
    }
  });

  canvas.addEventListener(
    "wheel",
    (event) => {
      event.preventDefault();
      camera.zoom(event.deltaY < 0 ? ZoomStep : 1 / ZoomStep, event.offsetX, event.offsetY);
      changed();
    },
    { passive: false }
  );

  window.addEventListener("keydown", (event) => {
    if (editing(event.target)) {
      return;
    }
    const center = { x: canvas.clientWidth / 2, y: canvas.clientHeight / 2 };
    const moves = { ArrowLeft: [PanStep, 0], ArrowRight: [-PanStep, 0], ArrowUp: [0, PanStep], ArrowDown: [0, -PanStep] };
    if (event.key === "r" || event.key === "R") {
      view.orientation = (view.orientation + 1) % 4;
      probeHover();
    } else if (event.key === "Escape") {
      view.drag = undefined;
      client.clearProbe();
    } else if (event.key in moves) {
      camera.pan(...moves[event.key]);
      changed();
    } else if (event.key === "+" || event.key === "=" || event.key === "-") {
      camera.zoom(event.key === "-" ? 1 / ZoomStep : ZoomStep, center.x, center.y);
      changed();
    } else if (event.key === " " && client.replica?.loop !== undefined) {
      event.preventDefault();
      if (client.replica.loop.paused) {
        client.resume();
      } else {
        client.pause();
      }
    }
  });
}
