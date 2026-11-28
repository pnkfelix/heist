// literals.mjs URL OUTDIR: the literal policies (M-x literals-as-images, -in-frames, -cleaned, -direct) in a real
// Chrome, by its DevTools protocol (literals.sh starts both). For each policy: what elements show the SVG and the
// HTML literal, whether their scripts ran, what a script that ran could see of the editor's page (its address has
// the token), and whether a real click reaches the HTML literal. A screen of each is written to OUTDIR.
const [url, out] = process.argv.slice(2);
const list = await (await fetch("http://127.0.0.1:9334/json/new?" + encodeURIComponent(url), { method: "PUT" })).json();
const ws = new WebSocket(list.webSocketDebuggerUrl);
let id = 0; const waiting = new Map();
ws.onmessage = (e) => { const m = JSON.parse(e.data); if (m.id && waiting.has(m.id)) { waiting.get(m.id)(m.result); waiting.delete(m.id); } };
await new Promise((r) => (ws.onopen = r));
const cmd = (method, params = {}) => new Promise((r) => { waiting.set(++id, r); ws.send(JSON.stringify({ id, method, params })); });
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const js = async (expr) => (await cmd("Runtime.evaluate", { expression: expr, returnByValue: true })).result.value;
const key = async (k, code, mods, text, vk) => {
  await cmd("Input.dispatchKeyEvent", { type: "keyDown", key: k, code, modifiers: mods, text: mods ? undefined : text, windowsVirtualKeyCode: vk });
  await cmd("Input.dispatchKeyEvent", { type: "keyUp", key: k, code, modifiers: mods });
};
const mx = async (name) => {
  await key("x", "KeyX", 1, undefined, 88);
  for (const ch of name) await key(ch, ch === "-" ? "Minus" : "Key" + ch.toUpperCase(), 0, ch, ch === "-" ? 189 : ch.toUpperCase().charCodeAt(0));
  await key("Enter", "Enter", 0, "\r", 13);
};
await cmd("Emulation.setDeviceMetricsOverride", { width: 900, height: 420, deviceScaleFactor: 1, mobile: false });
await sleep(1500);
const token = new URL(url).searchParams.get("t");
await js("window.__msgs = []; addEventListener('message', (e) => __msgs.push(e.data)); 0");
const policies = [["literals-as-images", "as images"], ["literals-in-frames", "in frames"], ["literals-cleaned", "cleaned"], ["literals-direct", "direct"]];
for (const [command, name] of policies) {
  await js("__msgs.length = 0; window.__probe = 0; window.__svgran = 0; 0");
  await mx(command); await sleep(1200);
  const shown = await js("JSON.stringify(Array.from(document.querySelectorAll('.image')).map((e) => e.tagName + (e.classList.contains('note') ? '.note' : '')))");
  // A real click in the middle of the last (the HTML) literal.
  const box = await js("JSON.stringify((() => { const e = Array.from(document.querySelectorAll('.image')).pop().getBoundingClientRect(); return [e.x + e.width / 2, e.y + 30]; })())").then(JSON.parse);
  const before = await js("JSON.stringify(cursor)");
  await cmd("Input.dispatchMouseEvent", { type: "mousePressed", x: box[0], y: box[1], button: "left", clickCount: 1 });
  await cmd("Input.dispatchMouseEvent", { type: "mouseReleased", x: box[0], y: box[1], button: "left", clickCount: 1 });
  await sleep(500);
  const msgs = JSON.parse(await js("JSON.stringify(__msgs)"));
  const said = (w) => msgs.some((m) => m && m.what === w);
  const leak = JSON.stringify(msgs).includes(token);
  console.log(name + ":");
  console.log("  elements:", shown, "| echo:", JSON.stringify((await js("rows[H-1].text")).trim().slice(0, 70)));
  console.log("  scripts ran: svg", said("svg ran"), "html", said("ran"), "| in the page's own window: svg", !!(await js("window.__svgran")), "html", !!(await js("window.__probe")));
  console.log("  a script was told the token:", leak, "| the click reached the literal:", said("clicked") || !!(await js("window.__clicked")),
              "| the editor's cursor moved:", before !== await js("JSON.stringify(cursor)"));
  const p = await cmd("Page.captureScreenshot", { format: "png" });
  (await import("fs")).writeFileSync(out + "/" + command + ".png", Buffer.from(p.data, "base64"));
  // Keys back to the editor (a click in a frame takes them).
  await js("document.getElementById('stage').focus(); 0");
}
await mx("literals-as-images"); await sleep(300);
ws.close(); process.exit(0);
