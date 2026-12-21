import { Capability } from "../protocol.js";
import { MaxSteps } from "../client.js";
import { button, element, numberInput, panel, row, select } from "../dom.js";

const Speeds = [25, 50, 100, 200, 500, 1000, 5000];

export function createLoopPanel({ client }) {
  const state = element("span");
  const ticks = numberInput(1, { min: "1", max: String(MaxSteps) });
  const speed = select(
    Speeds.map((percent) => [String(percent), `${percent} %`]),
    { onchange: () => client.speed(Number(speed.value)) }
  );
  const controls = [
    button("Pause", () => client.pause()),
    button("Resume", () => client.resume()),
    button("Step", () => client.step(Number(ticks.value))),
    ticks,
    speed
  ];
  const root = panel("Loop", row(state), row(...controls));
  return {
    root,
    update() {
      const loop = client.replica?.loop ?? client.welcome.loop;
      state.textContent = loop.paused ? "paused" : `running at ${loop.speed} %`;
      if (document.activeElement !== speed && Speeds.includes(loop.speed)) {
        speed.value = String(loop.speed);
      }
      controls.forEach((control) => {
        control.disabled = !client.can(Capability.Control);
      });
    }
  };
}
