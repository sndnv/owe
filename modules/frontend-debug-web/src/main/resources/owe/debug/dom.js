export function element(tag, properties = {}, ...children) {
  const node = document.createElement(tag);
  for (const [name, value] of Object.entries(properties)) {
    if (name.startsWith("on") && typeof value === "function") {
      node.addEventListener(name.slice(2), value);
    } else {
      node[name] = value;
    }
  }
  node.append(...children.filter((child) => child !== undefined && child !== null && child !== false));
  return node;
}

export function panel(title, ...children) {
  const body = element("div", { className: "body" }, ...children);
  const root = element("section", { className: "panel" });
  const heading = element("h2", { textContent: title, onclick: () => root.classList.toggle("collapsed") });
  root.append(heading, body);
  return root;
}

export function row(...children) {
  return element("div", { className: "row" }, ...children);
}

export function button(label, action) {
  return element("button", { type: "button", textContent: label, onclick: action });
}

export function numberInput(value, properties = {}) {
  return element("input", { type: "number", value: String(value), ...properties });
}

export function select(options, properties = {}) {
  return element(
    "select",
    properties,
    ...options.map(([value, label]) => element("option", { value, textContent: label }))
  );
}

export function textOf(text) {
  return element("span", { textContent: text.text, title: text.key });
}

export function table(headers, rows) {
  return element(
    "table",
    {},
    element("tr", {}, ...headers.map((header) => element("th", { textContent: header }))),
    ...rows.map((cells) =>
      element(
        "tr",
        {},
        ...cells.map((cell) => element("td", {}, cell instanceof Node ? cell : document.createTextNode(String(cell))))
      )
    )
  );
}

export function enumName(value, prefix) {
  return value.startsWith(prefix) ? value.slice(prefix.length).toLowerCase().replaceAll("_", " ") : value;
}

export function milliseconds(nanos) {
  return `${(Number(nanos) / 1000000).toFixed(3)} ms`;
}

export function editing(target) {
  return target instanceof HTMLInputElement || target instanceof HTMLSelectElement || target instanceof HTMLTextAreaElement;
}
