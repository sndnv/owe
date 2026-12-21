import { Capability, entityId } from "../protocol.js";
import { button, element, numberInput, panel, row, select, textOf } from "../dom.js";

const Actions = Object.freeze({
  place: ["type", "x", "y", "orientation"],
  placeLine: ["type", "fromX", "fromY", "toX", "toY", "routing"],
  placeArea: ["type", "x", "y", "width", "height"],
  demolish: ["x", "y", "width", "height"],
  undo: []
});

const Optional = new Set(["orientation"]);

const Shown = 20;

export function createConsolePanel({ client }) {
  const welcome = client.welcome;
  const action = select(
    Object.keys(Actions).map((name) => [name, name]),
    { onchange: () => layout() }
  );
  const type = select(welcome.entityTypes.filter((entry) => entry.placed).map((entry) => [entry.name, entry.name]));
  const numbers = new Map(
    ["x", "y", "orientation", "fromX", "fromY", "toX", "toY", "routing", "width", "height"].map((name) => [
      name,
      numberInput(Optional.has(name) ? "" : ["width", "height"].includes(name) ? 1 : 0, { placeholder: name, title: name })
    ])
  );
  const fields = new Map([["type", type], ...numbers]);
  const send = button("Send", () => {
    const spec = Object.fromEntries(
      Actions[action.value]
        .map((name) => [name, name === "type" ? type.value : fields.get(name).value])
        .filter(([name, value]) => !(Optional.has(name) && value === ""))
        .map(([name, value]) => [name, name === "type" ? value : Number(value)])
    );
    message.textContent = "";
    const sequence = action.value === "undo" ? client.undo() : client[action.value](spec);
    if (sequence === undefined) {
      message.textContent = action.value === "undo" ? "nothing to undo" : "not sent";
    }
  });
  const kind = select(welcome.actionKinds.map((name) => [name, name]));
  const target = element("input", { placeholder: "target entity id (optional)" });
  const body = element("input", { placeholder: "body (base64)" });
  const sendModule = button("Send", () => {
    message.textContent = "";
    try {
      atob(body.value);
    } catch {
      message.textContent = "the body is not base64";
      return;
    }
    const entity = entityId(target.value);
    if (entity === undefined && target.value.trim() !== "") {
      message.textContent = "invalid entity id";
      return;
    }
    client.moduleAction({ kind: kind.value, target: entity, body: body.value });
  });
  const message = element("div", { className: "danger" });
  const outcomes = element("div", { className: "scroll" });
  const layout = () => {
    for (const [name, field] of fields) {
      field.hidden = !Actions[action.value].includes(name);
    }
  };
  layout();
  const root = panel(
    "Input console",
    row(action, ...fields.values(), send),
    ...(welcome.actionKinds.length > 0 ? [row(kind, target, body, sendModule)] : []),
    message,
    outcomes
  );
  let shown = undefined;
  return {
    root,
    update() {
      const enabled = client.can(Capability.Input);
      [action, send, kind, target, body, sendModule, ...fields.values()].forEach((control) => {
        control.disabled = !enabled;
      });
      const latest = client.outcomes.at(-1);
      if (latest === shown) {
        return;
      }
      shown = latest;
      outcomes.replaceChildren(
        ...client.outcomes
          .slice(-Shown)
          .reverse()
          .map((outcome) =>
            element(
              "div",
              { className: outcome.result === "rejected" ? "danger" : outcome.result === "partial" ? "muted" : "good" },
              `#${outcome.sequence} ${outcome.action === undefined ? "?" : Object.keys(outcome.action)[0]} ${outcome.result}`,
              outcome.reason === undefined ? undefined : ": ",
              outcome.reason === undefined ? undefined : textOf(outcome.reason),
              outcome.skipped.length > 0 ? ` (${outcome.skipped.length} tile(s) skipped)` : undefined
            )
          )
      );
    }
  };
}
