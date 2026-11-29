#!/usr/bin/env node
// Generates htmx4.html-data.json (VS Code "HTML custom data" format) for htmx 4.
// Edit the tables below, then run: node gen-data.mjs > htmx4.html-data.json
const DOCS = "https://four.htmx.org/reference/attributes/";

const valueSets = [
  { name: "hx-swap", values: [
    ["innerHTML", "Replace the target's children (default)."],
    ["outerHTML", "Replace the whole target element."],
    ["outerSync", "Like outerHTML, synchronised with the swap lifecycle."],
    ["innerMorph", "Morph the target's children (preserves focus/state)."],
    ["outerMorph", "Morph the whole target element."],
    ["textContent", "Set the target's text content (no HTML parsing)."],
    ["before", "Alias of beforebegin."], ["beforebegin", "Insert before the target."],
    ["prepend", "Alias of afterbegin."], ["afterbegin", "Insert before the target's first child."],
    ["append", "Alias of beforeend."], ["beforeend", "Insert after the target's last child."],
    ["after", "Alias of afterend."], ["afterend", "Insert after the target."],
    ["delete", "Remove the target, ignoring the response."],
    ["none", "Don't swap (out-of-band swaps still run)."],
  ]},
  { name: "hx-target", values: [
    ["this", "The element itself."], ["closest ", "Closest ancestor matching a selector."],
    ["find ", "First descendant matching a selector."], ["next", "Next sibling (optionally `next <sel>`)."],
    ["previous", "Previous sibling (optionally `previous <sel>`)."], ["body", "The document body."],
  ]},
  { name: "hx-trigger", values: [
    ["click", ""], ["submit", ""], ["change", ""], ["input changed delay:500ms", "Debounced input."],
    ["keyup changed delay:500ms", "Debounced keyup."], ["load", "Fires when the element loads."],
    ["revealed", "Fires when scrolled into view."], ["intersect once", "IntersectionObserver, once."],
    ["every 2s", "Polling."],
  ]},
  { name: "hx-sync", values: [
    ["this:drop", ""], ["this:abort", ""], ["this:replace", ""],
    ["this:queue first", ""], ["this:queue last", ""], ["this:queue all", ""],
    ["closest form:abort", ""],
  ]},
  { name: "hx-bool", values: [["true", ""], ["false", ""]] },
  { name: "hx-url-bool", values: [["true", "Use the request URL."], ["false", "Disable."]] },
  { name: "hx-oob", values: [["true", "outerHTML swap by id."], ["innerHTML", ""], ["outerHTML", ""],
    ["innerMorph", ""], ["outerMorph", ""], ["beforebegin", ""], ["afterbegin", ""],
    ["beforeend", ""], ["afterend", ""], ["delete", ""], ["none", ""]] },
  { name: "hx-encoding", values: [["multipart/form-data", "Needed for file uploads."]] },
  { name: "hx-include", values: [["closest form", "Include the enclosing form (needed for hx-get/hx-delete in htmx 4)."],
    ["this", ""], ["find input", ""]] },
  { name: "hx-method", values: ["get", "post", "put", "patch", "delete", "query"].map((m) => [m, ""]) },
].map(({ name, values }) => ({ name, values: values.map(([n, d]) => (d ? { name: n, description: d } : { name: n })) }));

// [name, description, valueSet?, inheritable?]
const core = [
  ["hx-get", "Issue a GET to the URL. In htmx 4 it no longer includes the enclosing form; add `hx-include=\"closest form\"`.", null, false],
  ["hx-post", "Issue a POST to the URL.", null, false],
  ["hx-put", "Issue a PUT to the URL.", null, false],
  ["hx-patch", "Issue a PATCH to the URL.", null, false],
  ["hx-delete", "Issue a DELETE to the URL. In htmx 4 it no longer includes the enclosing form.", null, false],
  ["hx-query", "Issue a QUERY request to the URL.", null, false],
  ["hx-action", "URL that receives the request (use with `hx-method`).", null, false],
  ["hx-method", "HTTP method for the request (use with `hx-action`).", "hx-method", true],
  ["hx-trigger", "When the element issues requests: `event[filter] modifiers`. Modifiers: `changed`, `delay:`, `throttle:`, `from:`, `target:`, `prevent`, `stop`, `halt`, `capture`, `passive`, `once`. The `queue` modifier was removed (use `hx-sync`).", "hx-trigger", true],
  ["hx-target", "Where the response is inserted (CSS or extended selector).", "hx-target", true],
  ["hx-swap", "How the response is inserted. Modifiers: `swap:`, `settle:`, `transition:`, `ignoreTitle`, `strip`, `focusScroll`, `swapEmpty`, `scroll:`, `show:`, `target:`.", "hx-swap", true],
  ["hx-select", "CSS selector picking which part of the response is inserted.", null, true],
  ["hx-select-oob", "Response elements (by id) to swap out-of-band.", null, true],
  ["hx-swap-oob", "Marks a response element for an out-of-band swap by matching `id`. In htmx 4 OOB swaps run after the main swap.", "hx-oob", false],
  ["hx-confirm", "Confirmation prompt before the request. Supports `js:` prefix (replaces `hx-prompt`).", null, true],
  ["hx-on", "Extended form: `hx-on=\"event[filter] modifiers, ... -> js\"`. Use this for camelCase events (attribute names are lowercased).", null, false],
  ["hx-vals", "Extra request values as JSON, or `js:{...}` (replaces `hx-vars`).", null, true],
  ["hx-include", "Include values from other elements (extended selector).", "hx-include", true],
  ["hx-headers", "Extra request headers as JSON (or `js:`).", null, true],
  ["hx-encoding", "Request encoding type.", "hx-encoding", true],
  ["hx-push-url", "Push a URL into browser history (`true`, `false`, or a URL).", "hx-url-bool", true],
  ["hx-replace-url", "Replace the current URL in history (`true`, `false`, or a URL).", "hx-url-bool", true],
  ["hx-history-elt", "Element swapped on history restore.", null, false],
  ["hx-boost", "Convert links and forms into AJAX requests.", "hx-bool", true],
  ["hx-preload", "Preload content before the user triggers the request.", null, true],
  ["hx-pending", "Show custom content while a request is in flight.", null, true],
  ["hx-indicator", "Element(s) that get the `htmx-request` class during requests.", null, true],
  ["hx-status", "Per-status behaviour, e.g. `404:target:#errors 5xx:swap:none`. Keys: `swap:`, `target:`, `select:`, `push:`, `replace:`, `transition:`.", null, true],
  ["hx-sync", "Coordinate requests between elements: `<selector>:drop|abort|replace|queue first|last|all`.", "hx-sync", true],
  ["hx-validate", "Run form validation before the request (non-form elements).", "hx-bool", true],
  ["hx-disable", "Elements to disable while the request is in flight (was `hx-disabled-elt` in htmx 2).", null, true],
  ["hx-ignore", "Turn off htmx processing for this element and its children (was `hx-disable` in htmx 2).", null, false],
  ["hx-preserve", "Keep this element unchanged across swaps (needs a stable `id`).", null, false],
  ["hx-morph-skip", "Freeze this element during morph swaps.", null, false],
  ["hx-morph-skip-children", "Morph this element's attributes but keep its children.", null, false],
  ["hx-config", "Per-element request config: JSON or `key:value` (timeout, credentials, ...). Replaces `hx-request`.", null, true],
];

const extensions = [
  ["hx-sse:connect", "**SSE extension** (load `ext/hx-sse.js`). Open a persistent SSE connection to the URL."],
  ["hx-sse:close", "**SSE extension.** Close the connection after the named event."],
  ["hx-ws:connect", "**WebSocket extension** (load `ext/hx-ws.js`). Open a WebSocket; incoming HTML swaps into this element."],
  ["hx-ws:send", "**WebSocket extension.** Send form data + `hx-vals` as JSON over the nearest `hx-ws:connect`."],
];

// hx-on:<event>. `::` is shorthand for `htmx:`. camelCase events are omitted (attribute names get lowercased).
const domEvents = ["click", "submit", "change", "input", "keyup", "keydown", "load", "focus", "blur"];
const htmxEvents = [
  "config:request", "confirm", "before:request", "before:response", "after:request", "response:error",
  "before:swap", "before:settle", "after:settle", "after:swap", "finally:swap", "finally:request",
  "error", "abort", "before:init", "after:init", "before:process", "after:process",
  "before:cleanup", "after:cleanup", "before:history:update", "after:history:update",
  "after:history:push", "after:history:replace", "before:history:restore",
];

const ref = (name) => [{ name: "htmx 4 docs", url: DOCS + name.replace(/:.*/, "") }];
const attrs = [];
for (const [name, description, valueSet, inheritable] of core) {
  attrs.push({ name, description, ...(valueSet && { valueSet }), references: ref(name) });
  if (inheritable) {
    attrs.push({
      name: `${name}:inherited`,
      description: `\`${name}\`, inherited by all descendants (htmx 4 inheritance is explicit).\n\n${description}`,
      ...(valueSet && { valueSet }), references: ref(name),
    });
  }
}
attrs.push({ name: "hx-include:inherited:append", description: "Add to the inherited `hx-include` value instead of replacing it.", valueSet: "hx-include", references: ref("hx-include") });
for (const [name, description] of extensions) attrs.push({ name, description });
for (const e of domEvents) attrs.push({ name: `hx-on:${e}`, description: `Run JavaScript on \`${e}\`. In scope: \`this\`, \`event\`, \`event.detail\` props, htmx methods.`, references: ref("hx-on") });
for (const e of htmxEvents) attrs.push({ name: `hx-on::${e}`, description: `Run JavaScript on \`htmx:${e}\`.`, references: ref("hx-on") });

process.stdout.write(JSON.stringify({ version: 1.1, globalAttributes: attrs, valueSets }, null, 2) + "\n");
