import { Capability, NoEntity, entityId } from "../protocol.js";
import { positionOf } from "../replica.js";
import { button, element, enumName, panel, row, table } from "../dom.js";

export function createInspectorPanel({ client, centerOn }) {
  const id = element("input", { placeholder: "entity id" });
  const message = element("div", { className: "danger" });
  const add = button("Inspect", () => {
    const entity = entityId(id.value);
    message.textContent = entity === undefined && id.value.trim() !== "" ? "invalid entity id" : "";
    if (entity !== undefined) {
      client.inspect([...client.inspected, entity]);
      id.value = "";
    }
  });
  const list = element("div");
  const cards = new Map();
  const root = panel("Inspector", row(id, add), message, list);
  return {
    root,
    update() {
      const enabled = client.can(Capability.Debug);
      id.disabled = !enabled;
      add.disabled = !enabled;
      for (const [entity, card] of cards) {
        if (!client.inspected.has(entity)) {
          card.root.remove();
          cards.delete(entity);
        }
      }
      for (const entity of client.inspected) {
        if (!cards.has(entity)) {
          cards.set(entity, createCard(client, entity, centerOn));
          list.append(cards.get(entity).root);
        }
        cards.get(entity).update();
      }
    }
  };
}

function positionIn(replica, entity) {
  const record = replica?.entities.get(entity);
  if (record === undefined) {
    return undefined;
  }
  return record.placed !== undefined ? { x: record.placed.x, y: record.placed.y } : positionOf(record.mobile, replica.tick);
}

function createCard(client, entity, centerOn) {
  const name = element("strong");
  const trace = button("Trace", () => client.toggleTraced(entity));
  const center = button("Center", () => {
    const position = positionIn(client.replica, entity);
    if (position !== undefined) {
      centerOn(position.x + 0.5, position.y + 0.5);
    }
  });
  const remove = button("Remove", () => client.toggleInspected(entity));
  const details = element("div", { className: "muted" });
  const fields = element("div");
  const root = element(
    "div",
    { className: "entity" },
    row(name, element("span", { className: "muted", textContent: `#${entity}` }), trace, center, remove),
    details,
    fields
  );
  let shown = undefined;
  return {
    root,
    update() {
      const replica = client.replica;
      const inspected = replica?.inspected.get(entity);
      const record = replica?.entities.get(entity);
      name.textContent = inspected?.type ?? record?.type ?? "not in view";
      trace.textContent = client.traced.has(entity) ? "Untrace" : "Trace";
      center.disabled = record === undefined;
      const mobile = record?.mobile;
      details.textContent =
        mobile === undefined
          ? ""
          : `${mobile.status} at ${mobile.location.x}, ${mobile.location.y} (${mobile.location.layer}), ` +
            (mobile.target === NoEntity ? "no target" : `target #${mobile.target}`);
      if (inspected === shown) {
        return;
      }
      shown = inspected;
      fields.replaceChildren(
        ...(inspected === undefined
          ? []
          : [
              table(
                ["field", "value", "kind"],
                inspected.fields.map((field) => [
                  field.name,
                  element("span", { textContent: field.text, title: `raw ${field.raw}` }),
                  enumName(field.kind, "COLUMN_KIND_")
                ])
              )
            ])
      );
    }
  };
}
