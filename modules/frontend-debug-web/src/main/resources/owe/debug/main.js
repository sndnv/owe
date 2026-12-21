import { Camera } from "./camera.js";
import { DebugClient } from "./client.js";
import { Renderer } from "./render.js";
import { View, attachInteraction } from "./interaction.js";
import { createStatus } from "./panels/status.js";
import { createLoopPanel } from "./panels/loop.js";
import { createHudPanel } from "./panels/hud.js";
import { createViewPanel } from "./panels/view.js";
import { createToolsPanel } from "./panels/tools.js";
import { createInspectorPanel } from "./panels/inspector.js";
import { createTracePanel } from "./panels/trace.js";
import { createPerfPanel } from "./panels/perf.js";
import { createConsolePanel } from "./panels/console.js";
import { createCheckpointsPanel } from "./panels/checkpoints.js";

const DefaultRate = 10;
const FollowDelay = 150;
const Kept = 500;

const map = document.getElementById("map");
const canvas = document.getElementById("canvas");
const tooltip = document.getElementById("tooltip");
const aside = document.getElementById("panels");
const size = { width: 0, height: 0 };
const view = new View();
const renderer = new Renderer(canvas);
const socket = new WebSocket(`${location.protocol === "https:" ? "wss" : "ws"}://${location.host}/session`);
const client = new DebugClient({
  send: (text) => socket.send(text),
  language: navigator.language.split("-")[0],
  clock: () => performance.now(),
  listener: (kind) => {
    dirty = true;
    if (kind === "welcome" && camera === undefined) {
      start();
    }
  },
  limit: Kept
});
const status = createStatus(document.getElementById("status"), client);
let camera = undefined;
let panels = [];
let dirty = true;
let followTimer = undefined;

function changed() {
  clearTimeout(followTimer);
  followTimer = setTimeout(() => client.follow(camera, size.width, size.height), FollowDelay);
}

function centerOn(x, y) {
  camera.center(x, y, size.width, size.height);
  changed();
}

function subscribeTo(space) {
  const description = client.welcome.spaces.find((candidate) => candidate.id === space);
  if (description.width > 0) {
    camera.tileSize = Math.max(
      camera.minimumTileSize,
      Math.min(camera.maximumTileSize, Math.floor(Math.min(size.width / description.width, size.height / description.height)))
    );
  }
  camera.center(description.width / 2, description.height / 2, size.width, size.height);
  client.subscribe({
    space,
    viewport: camera.viewport(size.width, size.height),
    overlays: [],
    detail: camera.detail(),
    rate: client.subscription?.rate ?? DefaultRate
  });
}

function start() {
  const welcome = client.welcome;
  camera = new Camera({ chunkSize: welcome.chunkSize, tileSize: 16, minimumTileSize: 0.5, maximumTileSize: 64, chunksBelow: 4 });
  view.placeType = welcome.entityTypes.find((type) => type.placed)?.name;
  attachInteraction({ canvas, tooltip, client, camera, view, changed, now: () => performance.now() });
  const context = { client, view, subscribeTo, centerOn };
  panels = [
    createLoopPanel(context),
    createViewPanel(context),
    createToolsPanel(context),
    createHudPanel(context),
    createInspectorPanel(context),
    createTracePanel(context),
    createPerfPanel(context),
    createConsolePanel(context),
    createCheckpointsPanel(context)
  ];
  aside.replaceChildren(...panels.map((entry) => entry.root));
  const mapped = welcome.spaces.find((description) => description.width > 0) ?? welcome.spaces[0];
  if (mapped !== undefined) {
    subscribeTo(mapped.id);
  }
}

function resize() {
  const box = map.getBoundingClientRect();
  size.width = box.width;
  size.height = box.height;
  renderer.resize(box.width, box.height, window.devicePixelRatio || 1);
  if (camera !== undefined) {
    changed();
  }
}

function frame(now) {
  if (dirty) {
    dirty = false;
    status.update();
    panels.forEach((entry) => entry.update());
  }
  if (camera !== undefined) {
    renderer.draw({ client, camera, view, now });
  }
  requestAnimationFrame(frame);
}

socket.addEventListener("open", () => client.opened());
socket.addEventListener("message", (event) => client.receive(event.data));
socket.addEventListener("close", () => client.disconnected());
aside.addEventListener("click", () => {
  dirty = true;
});
aside.addEventListener("change", () => {
  dirty = true;
});
new ResizeObserver(resize).observe(map);
window.addEventListener("keydown", () => {
  dirty = true;
});
resize();
requestAnimationFrame(frame);
