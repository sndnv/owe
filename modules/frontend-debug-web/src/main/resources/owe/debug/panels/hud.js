import { element, panel, textOf } from "../dom.js";

export function createHudPanel({ client }) {
  const list = element("div");
  const root = panel("HUD", list);
  return {
    root,
    update() {
      const hud = client.replica?.hud ?? [];
      list.replaceChildren(...hud.map((text) => element("div", {}, textOf(text))));
    }
  };
}
