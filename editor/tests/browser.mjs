// browser.mjs URL OUT.png: the editor's page (web.html) in a real Chrome, by its DevTools protocol
// (browser.sh starts both): real keys and a real click, and the "working" mark during a slow command.
const [url, out] = process.argv.slice(2);
const list = await (await fetch("http://127.0.0.1:9333/json/new?" + encodeURIComponent(url), { method: "PUT" })).json();
const ws = new WebSocket(list.webSocketDebuggerUrl);
let id = 0; const waiting = new Map();
ws.onmessage = (e) => { const m = JSON.parse(e.data); if (m.id && waiting.has(m.id)) { waiting.get(m.id)(m.result); waiting.delete(m.id); } };
await new Promise((r) => (ws.onopen = r));
const cmd = (method, params = {}) => new Promise((r) => { waiting.set(++id, r); ws.send(JSON.stringify({ id, method, params })); });
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const js = async (expr) => (await cmd("Runtime.evaluate", { expression: expr, returnByValue: true })).result.value;
const key = async (k, code, mods, text) => {
  await cmd("Input.dispatchKeyEvent", { type: "keyDown", key: k, code, modifiers: mods, text: mods ? undefined : text, windowsVirtualKeyCode: k.toUpperCase().charCodeAt(0) });
  await cmd("Input.dispatchKeyEvent", { type: "keyUp", key: k, code, modifiers: mods });
};
await cmd("Emulation.setDeviceMetricsOverride", { width: 1100, height: 600, deviceScaleFactor: 1, mobile: false });
await sleep(1500);
console.log("status:", await js('document.getElementById("status").textContent'), "| size:", await js("H + 'x' + W"));
console.log("busy at rest:", await js('document.getElementById("busy").classList.contains("on")'));
// A plain key: settles in ~100 ms, so the indicator should never show.
await key("a", "KeyA", 0, "a");
let seen = false; for (let i = 0; i < 8; i++) { await sleep(60); seen = seen || await js('document.getElementById("busy").classList.contains("on")'); }
console.log("busy during a plain key:", seen, "| row 0 starts:", JSON.stringify((await js("rows[0].text")).slice(0, 12)));
// A real mouse click on row 3, column 5.
const box = await js("JSON.stringify(document.getElementById('grid').getBoundingClientRect())").then(JSON.parse);
const cell = await js("JSON.stringify([cw, ch])").then(JSON.parse);
const x = box.x + cell[0] * 5.5, y = box.y + cell[1] * 3.5;
await cmd("Input.dispatchMouseEvent", { type: "mousePressed", x, y, button: "left", clickCount: 1 });
await cmd("Input.dispatchMouseEvent", { type: "mouseReleased", x, y, button: "left", clickCount: 1 });
await sleep(400);
console.log("cursor after a click at row 3, column 5:", await js("JSON.stringify(cursor)"));
// C-c r: the flow analysis's callers, slow on a big directory.
await key("c", "KeyC", 2); await key("r", "KeyR", 0, "r");
const t0 = Date.now(); let first = -1, last = -1, shot = false;
for (let i = 0; i < 400; i++) {
  await sleep(50);
  const on = await js('document.getElementById("busy").classList.contains("on")');
  if (on && first < 0) first = Date.now() - t0;
  if (on && !shot) { shot = true; const p = await cmd("Page.captureScreenshot", { format: "png" }); (await import("fs")).writeFileSync(out, Buffer.from(p.data, "base64")); }
  if (!on && first >= 0) { last = Date.now() - t0; break; }
}
console.log("busy during C-c r: shown after", first, "ms, hidden after", last, "ms");
console.log("echo area then:", JSON.stringify((await js("rows[H-1].text")).slice(0, 60)));
ws.close(); process.exit(0);
