import { Capability } from "../protocol.js";
import { button, element, numberInput, panel, row, textOf } from "../dom.js";

export function createCheckpointsPanel({ client }) {
  const take = button("Take checkpoint", () => client.checkpoint());
  const tick = numberInput(0, { min: "0" });
  const replay = button("Replay to tick", () => client.replayFrom(Math.max(0, Number(tick.value))));
  const list = element("div");
  const outcome = element("div");
  const root = panel("Checkpoints and replay", row(take), row(tick, replay), list, outcome);
  let shown = undefined;
  return {
    root,
    update() {
      const enabled = client.can(Capability.Control);
      [take, tick, replay].forEach((control) => {
        control.disabled = !enabled;
      });
      outcome.replaceChildren(...describe(client.controlOutcome));
      const loop = client.replica?.loop ?? client.welcome.loop;
      const signature = `${enabled} ${loop.checkpoints.join(",")}`;
      if (signature === shown) {
        return;
      }
      shown = signature;
      list.replaceChildren(
        ...loop.checkpoints.map((checkpoint) =>
          row(
            element("span", { textContent: `checkpoint at tick ${checkpoint}` }),
            Object.assign(button("Replay here", () => client.replayFrom(checkpoint)), { disabled: !enabled })
          )
        )
      );
    }
  };
}

function describe(outcome) {
  if (outcome === undefined || outcome.checksums !== undefined) {
    return [];
  }
  if (outcome.checkpoint !== undefined) {
    return [element("div", { className: "good", textContent: `checkpoint taken at tick ${outcome.checkpoint.tick}` })];
  }
  if (outcome.replayed !== undefined) {
    return [element("div", { className: "good", textContent: `replayed to tick ${outcome.replayed.tick}, paused` })];
  }
  return [element("div", { className: "danger" }, textOf(outcome.rejected.reason))];
}
