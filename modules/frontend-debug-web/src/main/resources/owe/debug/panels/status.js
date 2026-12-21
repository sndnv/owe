import { element, enumName } from "../dom.js";

export function createStatus(header, client) {
  const connection = element("strong");
  const module = element("span", { className: "muted" });
  const capabilities = element("span", { className: "muted" });
  const tick = element("span");
  const failure = element("span", { className: "danger" });
  header.append(connection, module, capabilities, tick, failure);
  return {
    update() {
      const welcome = client.welcome;
      connection.textContent = client.closed ? "closed" : welcome === undefined ? "connecting" : "connected";
      connection.className = client.closed ? "danger" : "good";
      if (welcome !== undefined) {
        module.textContent =
          `${welcome.module} (schema ${welcome.moduleSchema}, behavior ${welcome.moduleBehavior}) · ` +
          `engine schema ${welcome.engineSchema}, behavior ${welcome.engineBehavior}`;
        capabilities.textContent = welcome.capabilities.map((value) => enumName(value, "CAPABILITY_KIND_")).join(", ");
      }
      const replica = client.replica;
      tick.textContent = replica !== undefined && replica.started ? `tick ${replica.tick}` : "";
      failure.textContent = client.failure === undefined ? "" : client.failure.reason.text;
      failure.title = client.failure === undefined ? "" : client.failure.reason.key;
    }
  };
}
