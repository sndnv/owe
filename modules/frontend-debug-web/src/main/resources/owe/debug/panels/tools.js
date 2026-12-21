import { Capability } from "../protocol.js";
import { Tool } from "../interaction.js";
import { button, element, panel, row, select, textOf } from "../dom.js";

export function createToolsPanel({ client, view }) {
  const placeable = client.welcome.entityTypes.filter((type) => type.placed);
  const type = select(
    placeable.map((entry) => [entry.name, entry.name]),
    {
      onchange: () => {
        view.placeType = type.value;
        client.clearProbe();
      }
    }
  );
  const orientation = element("span");
  const tools = [
    [Tool.Inspect, "Inspect", Capability.Debug],
    [Tool.Place, "Place", Capability.Input],
    [Tool.Demolish, "Demolish", Capability.Input]
  ].map(([tool, label, capability]) => {
    const choice = button(label, () => {
      view.tool = tool;
      view.drag = undefined;
      client.clearProbe();
    });
    return { tool, choice, capability };
  });
  const rotate = button("Rotate (R)", () => {
    view.orientation = (view.orientation + 1) % 4;
  });
  const undo = element("button", {
    type: "button",
    textContent: "Undo last",
    onclick: () => client.undo(),
    onmouseenter: () => client.probeUndo(),
    onfocus: () => client.probeUndo(),
    onmouseleave: () => client.clearProbe(),
    onblur: () => client.clearProbe()
  });
  const probe = element("div");
  const root = panel(
    "Tools",
    row(...tools.map((entry) => entry.choice)),
    row(type, rotate, orientation),
    row(undo),
    probe,
    element("div", { className: "muted", textContent: "Drag with the right button or Shift to pan, wheel to zoom, Space to pause / resume." })
  );
  return {
    root,
    update() {
      tools.forEach((entry) => {
        entry.choice.classList.toggle("active", view.tool === entry.tool);
        entry.choice.disabled = !client.can(entry.capability);
      });
      [type, rotate].forEach((control) => {
        control.disabled = view.tool !== Tool.Place || !client.can(Capability.Input);
      });
      undo.disabled = !client.can(Capability.Input) || client.accepted.length === 0;
      if (view.placeType !== undefined) {
        type.value = view.placeType;
      }
      orientation.textContent = `orientation ${view.orientation}`;
      probe.replaceChildren(...describe(client.probeOutcome));
    }
  };
}

function describe(outcome) {
  if (outcome === undefined) {
    return [];
  }
  if (outcome.placing !== undefined) {
    const placing = outcome.placing;
    return [
      element("div", {
        className: placing.placements.length > 0 ? "good" : "danger",
        textContent: `${placing.placements.length} placement(s), price ${placing.price}, ${placing.skipped.length} tile(s) skipped`
      }),
      ...placing.skipped.slice(0, 5).map((entry) =>
        element("div", { className: "muted" }, `${entry.tile.x}, ${entry.tile.y}: `, textOf(entry.reason))
      )
    ];
  }
  if (outcome.demolishing !== undefined) {
    return [element("div", { textContent: `${outcome.demolishing.entities.length} entity(ies), price ${outcome.demolishing.price}` })];
  }
  if (outcome.undoing !== undefined) {
    const undoing = outcome.undoing;
    return [element("div", { textContent: `removes ${undoing.removing.length}, restores ${undoing.restoring.length}, price ${undoing.price}` })];
  }
  return [element("div", { className: "danger" }, textOf(outcome.rejected.reason))];
}
