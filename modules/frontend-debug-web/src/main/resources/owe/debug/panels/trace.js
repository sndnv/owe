import { NoEntity } from "../protocol.js";
import { button, element, enumName, panel, row, table } from "../dom.js";

const Shown = 100;

export function createTracePanel({ client }) {
  const count = element("span", { className: "muted" });
  const clear = button("Clear", () => {
    client.traces.length = 0;
  });
  const log = element("div", { className: "scroll" });
  const root = panel("Trace", row(count, clear), log);
  let shown = undefined;
  return {
    root,
    update() {
      const traces = client.traces;
      const latest = traces.at(-1);
      count.textContent = `${traces.length} event(s), tracing ${client.traced.size} entity(ies)`;
      if (shown === latest && log.childElementCount > 0) {
        return;
      }
      shown = latest;
      log.replaceChildren(
        table(
          ["tick", "entity", "event", "reason", "other", "detail"],
          traces
            .slice(-Shown)
            .reverse()
            .map((event) => [
              event.tick,
              event.entity,
              enumName(event.kind, "TRACE_KIND_"),
              event.reason === "WAKE_REASON_KIND_UNSPECIFIED" ? "" : enumName(event.reason, "WAKE_REASON_KIND_"),
              event.other === NoEntity ? "" : event.other,
              event.detail
            ])
        )
      );
    }
  };
}
