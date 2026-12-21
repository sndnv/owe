import { Capability } from "../protocol.js";
import { button, element, milliseconds, panel, row, table } from "../dom.js";

export function createPerfPanel({ client }) {
  const summary = element("div");
  const stages = element("div");
  const request = button("Checksums", () => client.checksums());
  const checksums = element("div");
  const root = panel("Perf", summary, stages, row(request), checksums);
  let report = undefined;
  return {
    root,
    update() {
      request.disabled = !client.can(Capability.Debug);
      const perf = client.perf;
      if (perf !== undefined) {
        const ticks = Math.max(1, perf.ticks);
        summary.textContent =
          `tick ${perf.tick} · ${perf.ticks} tick(s) · step ${milliseconds(Number(perf.stepNanos) / ticks)} / tick · ` +
          `inputs ${milliseconds(Number(perf.inputNanos) / ticks)} / tick`;
        stages.replaceChildren(
          table(
            ["space", "stage", "count", "total", "mean", "max"],
            [...perf.stages]
              .sort((left, right) => Number(right.totalNanos) - Number(left.totalNanos))
              .map((stage) => [
                stage.space,
                stage.stage,
                stage.count,
                milliseconds(stage.totalNanos),
                milliseconds(Number(stage.totalNanos) / Math.max(1, stage.count)),
                milliseconds(stage.maxNanos)
              ])
          )
        );
      } else {
        summary.textContent = client.can(Capability.Debug) ? "waiting for timings" : "needs the debug capability";
      }
      if (client.controlOutcome?.checksums !== undefined && client.controlOutcome.checksums !== report) {
        report = client.controlOutcome.checksums;
        checksums.replaceChildren(
          element("div", { className: "muted", textContent: `checksums at tick ${report.tick}` }),
          table(
            ["subsystem", "value"],
            report.values.map((value) => [value.subsystem, value.value])
          )
        );
      }
    }
  };
}
