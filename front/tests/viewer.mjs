// viewer.mjs CONSOLE-URL EDITOR-URL OUTDIR PORT: Heist's 3D viewer (front/viewer) in a real Chrome, by its DevTools
// protocol (viewer.sh starts everything). In the console's page, of a program that writes one model again and
// again (ring/demo/settling.fx): the model shown, orbit, pan and zoom by a real mouse and wheel, the model
// changed under its reader with the view kept, and a second model beside it. In the editor's page: a model
// literal shown, and turned. A screen of each step is written to OUTDIR.
const [consoleUrl, editorUrl, out, port] = process.argv.slice(2);
const fs = await import("fs");
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const r2 = (v) => v.map((x) => Math.round(x * 100) / 100);
async function page(url, width, height) {
  const tab = await (await fetch("http://127.0.0.1:" + port + "/json/new?" + encodeURIComponent(url), { method: "PUT" })).json();
  const ws = new WebSocket(tab.webSocketDebuggerUrl);
  let id = 0; const waiting = new Map(); const said = [];
  ws.onmessage = (e) => {
    const m = JSON.parse(e.data);
    if (m.id && waiting.has(m.id)) { waiting.get(m.id)(m.result); waiting.delete(m.id); }
    if (m.method === "Runtime.exceptionThrown") said.push("exception: " + JSON.stringify(m.params.exceptionDetails).slice(0, 240));
    if (m.method === "Runtime.consoleAPICalled" && m.params.type === "error") said.push("error: " + m.params.args.map((a) => a.value || a.description).join(" ").slice(0, 240));
  };
  await new Promise((r) => (ws.onopen = r));
  const cmd = (method, params = {}) => new Promise((r) => { waiting.set(++id, r); ws.send(JSON.stringify({ id, method, params })); });
  await cmd("Runtime.enable");
  await cmd("Emulation.setDeviceMetricsOverride", { width, height, deviceScaleFactor: 1, mobile: false });
  const js = async (expr) => (await cmd("Runtime.evaluate", { expression: expr, returnByValue: true })).result.value;
  const shot = async (name) => { const p = await cmd("Page.captureScreenshot", { format: "png" }); fs.writeFileSync(out + "/" + name + ".png", Buffer.from(p.data, "base64")); };
  const model = (k) => "document.querySelectorAll('heist-model')[" + k + "]";
  const view = async (k) => JSON.parse(await js("JSON.stringify(" + model(k) + ".view())"));
  const middle = async (k) => JSON.parse(await js("JSON.stringify((() => { const b = " + model(k) + ".getBoundingClientRect(); return [b.x + b.width / 2, b.y + b.height / 2]; })())"));
  const drag = async (k, button, mods, dx, dy) => {
    const [x, y] = await middle(k), b = button === "right" ? 2 : 1;
    await cmd("Input.dispatchMouseEvent", { type: "mousePressed", x, y, button, buttons: b, clickCount: 1, modifiers: mods });
    for (let i = 1; i <= 8; i++) await cmd("Input.dispatchMouseEvent", { type: "mouseMoved", x: x + dx * i / 8, y: y + dy * i / 8, button, buttons: b, modifiers: mods });
    await cmd("Input.dispatchMouseEvent", { type: "mouseReleased", x: x + dx, y: y + dy, button, buttons: 0, clickCount: 1, modifiers: mods });
    await sleep(600);
  };
  const wheel = async (k, clicks) => {
    const [x, y] = await middle(k);
    for (let i = 0; i < Math.abs(clicks); i++) await cmd("Input.dispatchMouseEvent", { type: "mouseWheel", x, y, deltaX: 0, deltaY: clicks < 0 ? -120 : 120 });
    await sleep(600);
  };
  const until = async (expr, ms) => { const end = Date.now() + ms; while (Date.now() < end) { if (await js(expr)) return true; await sleep(100); } return false; };
  return { js, shot, model, view, drag, wheel, until, said, cmd, close: () => ws.close() };
}

// The console.
{
  const p = await page(consoleUrl, 760, 700);
  console.log("console: a model shown:", await p.until(p.model(0) + " && " + p.model(0) + ".state === 'ready'", 15000),
              "| drawn:", await p.until(p.model(0) + ".frames > 0", 5000));
  await p.shot("1-console-first");
  const v0 = await p.view(0);
  await p.drag(0, "left", 0, 110, 35); const v1 = await p.view(0);
  console.log("  drag: orbit (the camera moved, as far from what it looks at):", r2(v1.position).join() !== r2(v0.position).join() && Math.abs(v1.distance - v0.distance) < 0.02);
  await p.drag(0, "right", 0, 50, 25); const v2 = await p.view(0);
  console.log("  right drag: pan (what it looks at moved):", r2(v2.target).join() !== r2(v1.target).join());
  await p.drag(0, "left", 8, -50, -25); const v3 = await p.view(0);
  console.log("  shift drag: pan back:", r2(v3.target).join() !== r2(v2.target).join());
  await p.wheel(0, -3); const v4 = await p.view(0);
  console.log("  wheel: zoom (nearer):", v4.distance < v3.distance - 0.05);
  const shown = +(await p.js(p.model(0) + ".dataset.shown"));
  const more = await p.until("+" + p.model(0) + ".dataset.shown >= " + (shown + 2), 8000);
  const v5 = await p.view(0);
  console.log("  the model changed", (+(await p.js(p.model(0) + ".dataset.shown")) - shown), "times since | the view kept:",
              more && JSON.stringify(r2(v5.position)) === JSON.stringify(r2(v4.position)) && JSON.stringify(r2(v5.target)) === JSON.stringify(r2(v4.target)));
  await p.shot("2-console-moved");
  const two = await p.until("document.querySelectorAll('heist-model').length === 2 && " + p.model(1) + ".state === 'ready'", 12000);
  console.log("  at the end:", JSON.stringify(JSON.parse(await p.js("JSON.stringify(Array.from(document.querySelectorAll('heist-model')).map((e) => [e.shadowRoot.getElementById('name').textContent, +e.dataset.shown, e.state]))"))), "| two models:", two);
  // Fit: the button (in the element's own tree).
  await p.js(p.model(0) + ".shadowRoot.getElementById('fit').click(); 0"); await sleep(500);
  const v6 = await p.view(0);
  console.log("  Fit: the view changed, to look at the model's middle:", Math.abs(v6.distance - v4.distance) > 0.05 && r2(v6.target).join() !== r2(v4.target).join());
  await p.js("document.getElementById('scroll').scrollTop = 0; 0"); await sleep(400);
  await p.shot("3-console-end");
  console.log("  the page's errors:", p.said.length ? p.said.slice(0, 4) : "none");
  p.close();
}
// The editor.
{
  const p = await page(editorUrl, 760, 560);
  console.log("editor: a model literal shown:", await p.until(p.model(0) + " && " + p.model(0) + ".state === 'ready'", 15000),
              "| kinds:", await p.js("JSON.stringify(kinds)"));
  const cursor = await p.js("JSON.stringify(cursor)");
  const v0 = await p.view(0);
  await p.drag(0, "left", 0, 90, 30); const v1 = await p.view(0);
  console.log("  drag: orbit:", r2(v1.position).join() !== r2(v0.position).join(), "| the editor's cursor moved:", cursor !== await p.js("JSON.stringify(cursor)"));
  await p.wheel(0, -2); const v2 = await p.view(0);
  console.log("  wheel: zoom:", v2.distance < v1.distance - 0.05, "| the editor's text scrolled:", (await p.js("rows[0].text")).indexOf("a cube") < 0);
  await p.shot("4-editor");
  console.log("  the page's errors:", p.said.length ? p.said.slice(0, 4) : "none");
  p.close();
}
process.exit(0);
