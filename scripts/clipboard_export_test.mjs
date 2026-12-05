import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import test from "node:test";
import vm from "node:vm";

const script = readFileSync(new URL(
  "../apps/symbrella_web/priv/static/assets/brain_report_copy.js", import.meta.url
), "utf8");

function browser({ clipboard, legacy = false } = {}) {
  const nodes = new Map();
  const calls = [];
  const listeners = {};
  function element(tag) {
    return {
      tag, children: [], dataset: {}, style: {}, value: undefined, textContent: "",
      appendChild(child) { this.children.push(child); if (child.id) nodes.set(child.id, child); },
      append(...children) { children.forEach(child => this.appendChild(child)); },
      remove() { if (this.id) nodes.delete(this.id); },
      setAttribute() {}, focus() {}, select() {}, setSelectionRange() {},
      querySelector() { return null; },
      addEventListener(type, fn) { this[type] = fn; },
      click() { calls.push(["download", this.download]); }
    };
  }
  const body = element("body");
  const document = {
    body,
    getElementById: id => nodes.get(id) || null,
    querySelector: selector => nodes.get(selector.slice(1)) || null,
    createElement: element,
    execCommand(command) {
      const field = body.children.filter(child => child.tag === "textarea").at(-1);
      calls.push([command, field.value]);
      return legacy;
    },
    addEventListener(type, fn, capture) { listeners[type] = { fn, capture }; }
  };
  const window = {};
  vm.runInNewContext(script, {
    document, window, navigator: { clipboard }, Date,
    Blob, URL: { createObjectURL: () => "blob:test", revokeObjectURL() {} },
    setTimeout: () => 0, clearTimeout() {}
  });
  const target = element("pre");
  target.innerText = "  exact snapshot  ";
  nodes.set("region-summary-copy-hippocampus", target);
  const button = element("button");
  button.id = "region-copy-button-hippocampus";
  button.dataset = {
    clipboardTarget: "#region-summary-copy-hippocampus", clipboardTitle: "hippocampus region state"
  };
  button.closest = () => button;
  async function click(control = button) {
    let prevented = false, stopped = false;
    await listeners.click.fn({
      target: control, preventDefault() { prevented = true; }, stopPropagation() { stopped = true; }
    });
    return { prevented, stopped };
  }
  return { nodes, calls, button, target, click, element, listeners, window };
}

test("native clipboard receives only the selected snapshot and one write", async () => {
  const writes = [];
  const b = browser({ clipboard: { writeText: async text => { writes.push(text); } } });
  assert.equal(b.listeners.click.capture, true);
  assert.deepEqual(await b.click(), { prevented: true, stopped: true });
  assert.deepEqual(writes, ["exact snapshot"]);
  assert.equal(b.nodes.get("brain-report-feedback").textContent, "Copied!");
  assert.equal(b.nodes.has("brain-report-export-dialog"), false);
});

test("insecure HTTP uses synchronous legacy copy and reads patched DOM", async () => {
  const b = browser({ legacy: true });
  const fresh = b.element("pre");
  fresh.innerText = "new snapshot";
  b.nodes.set("region-summary-copy-hippocampus", fresh);
  const pending = b.click();
  assert.deepEqual(b.calls, [["copy", "new snapshot"]]);
  await pending;
  assert.equal(b.nodes.get("brain-report-feedback").textContent, "Copied!");
});

test("denied native and legacy copy retain captured text for selection and download", async () => {
  const b = browser({ clipboard: { writeText: async () => { throw Error("denied"); } } });
  await b.click();
  assert.deepEqual(b.calls, [["copy", "exact snapshot"]]);
  const dialog = b.nodes.get("brain-report-export-dialog");
  assert.ok(dialog);
  const panel = dialog.children[0];
  assert.equal(panel.children[2].value, "exact snapshot");
  panel.children[3].children[1].click();
  assert.match(b.calls.at(-1)[1], /^symbrella-hippocampus-region-state-.*\.txt$/);
  assert.equal(b.nodes.get("brain-report-feedback").textContent, "Open report to copy");
});

test("missing target does not report success; unrelated links are untouched", async () => {
  const b = browser({ legacy: true });
  b.nodes.delete("region-summary-copy-hippocampus");
  await b.click();
  assert.equal(b.calls.length, 0);
  assert.match(b.nodes.get("brain-report-feedback").textContent, /No diagnostics/);
  assert.deepEqual(await b.click({ closest: () => null }), { prevented: false, stopped: false });
});

test("full report retains section structure", async () => {
  const writes = [];
  const b = browser({ clipboard: { writeText: async text => { writes.push(text); } } });
  const section = { getAttribute: key => key === "data-brain-report-section" ? "Selected Region" : "#region-summary-copy-hippocampus" };
  const root = {
    querySelectorAll: () => [section],
    querySelector: selector => selector === 'select[name="region"]' ? { value: "hippocampus" } : b.target
  };
  b.nodes.set("brain-report-root", root);
  const full = b.element("a");
  full.id = "brain-report-copy-btn";
  full.closest = () => full;
  await b.click(full);
  assert.match(writes[0], /Complete Brain Diagnostics/);
  assert.match(writes[0], /Selected region: hippocampus/);
  assert.match(writes[0], /===== Selected Region =====\nexact snapshot/);
});
