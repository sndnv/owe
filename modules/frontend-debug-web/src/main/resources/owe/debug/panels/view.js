import { Capability, Detail } from "../protocol.js";
import { button, element, enumName, panel, row, select } from "../dom.js";

const Rates = [1, 5, 10, 20, 30];

export function createViewPanel({ client, subscribeTo, centerOn }) {
  const welcome = client.welcome;
  const space = select(
    welcome.spaces.map((description) => [
      String(description.id),
      description.width > 0
        ? `space ${description.id} (${description.width} × ${description.height})`
        : `space ${description.id} (no map)`
    ]),
    { onchange: () => subscribeTo(Number(space.value)) }
  );
  const rate = select(
    [...Rates.filter((value) => value < welcome.maxRate), welcome.maxRate].map((value) => [String(value), `${value} / s`]),
    { onchange: () => client.change({ rate: Number(rate.value) }) }
  );
  const overlays = welcome.tileLayers.map((layer) => {
    const box = element("input", {
      type: "checkbox",
      onchange: () =>
        client.change({
          overlays: overlays.filter((entry) => entry.box.checked).map((entry) => entry.name)
        })
    });
    return { name: layer.name, box, label: element("label", {}, box, ` ${layer.name} (${enumName(layer.kind, "COLUMN_KIND_")})`) };
  });
  const detail = element("span", { className: "muted" });
  const center = button("Center", () => {
    const description = welcome.spaces.find((candidate) => candidate.id === client.space);
    centerOn(description.width / 2, description.height / 2);
  });
  const root = panel(
    "View",
    row(space, rate, center),
    row(detail),
    ...(overlays.length > 0 ? [element("div", {}, ...overlays.map((entry) => element("div", {}, entry.label)))] : [])
  );
  return {
    root,
    update() {
      const subscription = client.subscription;
      const enabled = client.can(Capability.Observe);
      [space, rate, ...overlays.map((entry) => entry.box)].forEach((control) => {
        control.disabled = !enabled;
      });
      if (subscription !== undefined) {
        space.value = String(subscription.space);
        rate.value = String(subscription.rate);
        overlays.forEach((entry) => {
          entry.box.checked = subscription.overlays.includes(entry.name);
        });
        const area = subscription.viewport;
        detail.textContent =
          `${subscription.detail === Detail.Tiles ? "tiles" : "chunk summaries"} · ` +
          `viewport ${area.x}, ${area.y}, ${area.width} × ${area.height}`;
      }
    }
  };
}
