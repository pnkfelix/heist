// xr.mjs URL OUTDIR PORT IWER.js: vault's page with an emulated headset. IWER (tests/iwer), a WebXR device
// written in JavaScript, is loaded into the test browser ahead of the page (xr.sh starts everything). Then:
// Enter VR; the world before the eyes at room size; a controller reaching into a box, taking it and moving
// it; the same into another box; the panel pressed; a box taken from afar by the controller's ray; and a
// hand with fingers, pinching.
const [url, out, port, iwerFile] = process.argv.slice(2);
const fs = await import("fs");
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const tab = await (await fetch("http://127.0.0.1:" + port + "/json/new?about:blank", { method: "PUT" })).json();
const ws = new WebSocket(tab.webSocketDebuggerUrl);
let id = 0; const waiting = new Map(); const said = [];
ws.onmessage = (e) => {
  const m = JSON.parse(e.data);
  if (m.id && waiting.has(m.id)) { waiting.get(m.id)(m.result); waiting.delete(m.id); }
  if (m.method === "Runtime.exceptionThrown") said.push("exception: " + JSON.stringify(m.params.exceptionDetails).slice(0, 400));
  if (m.method === "Runtime.consoleAPICalled" && m.params.type === "error") said.push("error: " + m.params.args.map((a) => a.value || a.description).join(" ").slice(0, 300));
};
await new Promise((r) => (ws.onopen = r));
const cmd = (method, params = {}) => new Promise((r) => { waiting.set(++id, r); ws.send(JSON.stringify({ id, method, params })); });
await cmd("Runtime.enable"); await cmd("Page.enable");
await cmd("Emulation.setDeviceMetricsOverride", { width: 1000, height: 700, deviceScaleFactor: 1, mobile: false });
// The emulated device, there before the page's own script runs.
await cmd("Page.addScriptToEvaluateOnNewDocument", { source: fs.readFileSync(iwerFile, "utf8") + "\n;window.__xr = new IWER.XRDevice(IWER.metaQuest3); window.__xr.installRuntime({ forceInstall: true });" });
// (forceInstall: Chrome has a WebXR of its own, which offers nothing here; IWER takes its place only if told to.)
await cmd("Page.navigate", { url });
const js = async (expr) => (await cmd("Runtime.evaluate", { expression: expr, returnByValue: true, awaitPromise: true })).result.value;
const get = async (expr) => JSON.parse(await js("JSON.stringify(" + expr + ")"));
const until = async (expr, ms) => { const end = Date.now() + ms; while (Date.now() < end) { if (await js(expr)) return true; await sleep(100); } return false; };
const shot = async (name) => { const p = await cmd("Page.captureScreenshot", { format: "png" }); fs.writeFileSync(out + "/" + name + ".png", Buffer.from(p.data, "base64")); };
const ok = (b) => (b ? "true" : "FALSE");
const st = () => get("vault.state()");
const r3 = (v) => v.map((x) => Math.round(x * 1000) / 1000);
console.log("the page, with a headset to offer:", ok(await until("window.vault && vault.state().shown > 0 && document.getElementById('vr').style.display !== 'none'", 15000)));
const b = await get("(() => { const r = document.getElementById('vr').getBoundingClientRect(); return [r.x + r.width / 2, r.y + r.height / 2]; })()");
await cmd("Input.dispatchMouseEvent", { type: "mousePressed", x: b[0], y: b[1], button: "left", buttons: 1, clickCount: 1 });
await cmd("Input.dispatchMouseEvent", { type: "mouseReleased", x: b[0], y: b[1], button: "left", buttons: 0, clickCount: 1 });
console.log("Enter VR: a session:", ok(await until("vault.state().xr", 8000)), "| this page's name to the others:", (await st()).agents.map((a) => a[0]).join(","));
await sleep(600);
// The world before the eyes: a box of it within reach, in metres.
const room = async (t) => get("vault.room('" + t + "')");
let a = await room("alpha"), k = await room("key");
console.log("the world at room size, before the eyes: alpha at", r3(a), "| within 2 m, in front:", ok(Math.hypot(a[0], a[1] - 1.2, a[2]) < 2 && a[2] < 0));
// A hand (here a controller's place) reaches into the token, pinches, moves, lets go.
const hand = "__xr.controllers.right";
const put = async (p) => { await js(hand + ".position.set(" + p.join(",") + "); 0"); await sleep(120); };
// (Let go after a moment's rest, as a hand does: the box is left where the hand was 120 ms before.)
const pinch = async (v) => { if (!v) await sleep(300); await js(hand + ".updateButtonValue('trigger', " + v + "); 0"); await sleep(250); };
let was = await get("vault.box('key')");
await put(k); await pinch(1);
await put([k[0] + 0.05, k[1] + 0.02, k[2]]); await put([k[0] + 0.12, k[1] + 0.05, k[2]]);
await pinch(0); await sleep(300);
let now = await get("vault.box('key')");
console.log("reached into a token, pinched, moved 12 cm across, let go: moved:", ok(now.x > was.x && now.y > was.y), "(x " + was.x + " -> " + now.x + ") | chosen:", ok((await st()).chosen === now.id));
// Carried into the open box, and let go there: put in it.
k = await room("key"); a = await room("alpha");
await put(k); await pinch(1); await put([(k[0] + a[0]) / 2, (k[1] + a[1]) / 2, (k[2] + a[2]) / 2]); await put(a); await pinch(0); await sleep(300);
now = await get("vault.box('key')");
console.log("carried into the open box and let go: its parent is that box:", ok(now.parent === (await get("vault.box('alpha')")).id));
// The panel: the word for a new box, pressed by the hand.
const keys = await get("vault.panel()"), add = keys.find((x) => x[0] === "add")[1];
let count = (await st()).boxes;
await put([0.3, 1.0, -0.2]); await put(add); await pinch(1); await pinch(0); await sleep(300);
console.log("the panel's '+ box' pressed by the hand: one more box:", ok((await st()).boxes === count + 1));
// From afar: the hand 70 cm back from a box's name, pointing at it; its ray takes it.
was = await get("vault.box('alpha')");
const tag = await get("vault.tagRoom('alpha')");
const from = [tag[0], tag[1], tag[2] + 0.7];
await js(hand + ".quaternion.set(0, 0, 0, 1); 0"); await put(from); await pinch(1);
await put([from[0] + 0.06, from[1], from[2]]); await put([from[0] + 0.15, from[1], from[2]]); await pinch(0); await sleep(300);
now = await get("vault.box('alpha')");
console.log("from 70 cm off, by the ray, moved 15 cm across: moved:", ok(now.x > was.x), "(x " + was.x + " -> " + now.x + ")");
// A portal, in the headset: an alias of the open box, made by the panel; what that box holds is seen through it.
a = await room("alpha");
// (Chosen by a pinch in a corner of it, clear of what it holds: the innermost box at a pinch is the one taken.)
await put([a[0] - 0.27, a[1] + 0.2, a[2] + 0.2]); await pinch(1); await pinch(0);
console.log("a pinch in the open box's own corner: it is chosen:", ok((await st()).chosen === (await get("vault.box('alpha')")).id));
const al = keys.find((x) => x[0] === "alias")[1];
await put([0.3, 1.0, -0.2]); await put(al); await pinch(1); await pinch(0); await sleep(500);
const doors = await get("vault.portals()");
console.log("the panel's 'alias', with the open box chosen: a portal onto it:", ok(doors.length === 1 && doors[0].through.length >= 1), "(through it: " + (doors[0] ? doors[0].through.join(", ") : "") + ")");
await shot("xr-1");
// A hand with fingers: the end of the first finger is where it reaches; a pinch takes.
await js("__xr.primaryInputMode = 'hand'; 0"); await sleep(600);
const tips = await get("vault.tips()");
const palm = await get("[__xr.hands.right.position.x, __xr.hands.right.position.y, __xr.hands.right.position.z]");
const tip = tips[1] || tips[0], off = [tip[0] - palm[0], tip[1] - palm[1], tip[2] - palm[2]];
console.log("hands: a finger's end is told, apart from the hand's own place:", ok(tips.length === 2 && Math.hypot(...off) > 0.02), r3(off));
const reach = async (p) => { await js("__xr.hands.right.position.set(" + [p[0] - off[0], p[1] - off[1], p[2] - off[2]].join(",") + "); 0"); await sleep(150); };
const squeeze = async (v) => { await js("__xr.hands.right.updatePinchValue(" + v + "); 0"); await sleep(300); };
const made = (await get("vault.kidsOf(0)")).filter((t) => t.startsWith("box "))[0];
let m0 = await get("vault.box('" + made + "')"), mr = await room(made);
await reach(mr); await squeeze(1); await sleep(600);
const y0 = (await get("vault.box('" + made + "')")).y;
await reach([mr[0], mr[1] + 0.06, mr[2]]); await reach([mr[0], mr[1] + 0.14, mr[2]]); await sleep(400);
const y1 = (await get("vault.box('" + made + "')")).y, r1 = await room(made);
await squeeze(0); await sleep(500);
const m1 = await get("vault.box('" + made + "')"), r2 = await room(made);
// (A thing is taken where the pinch closes, and carried by the wrist: the fingers' closing and opening, which
// move the pinch's place by centimetres, do not move the box.)
console.log("a finger and thumb in the new box, pinched: taken:", ok((await st()).chosen === m0.id), "| the pinch closing did not move it:", ok(Math.abs(y0 - m0.y) <= 3),
            "| the hand raised 14 cm: up by 140:", ok(Math.abs((y1 - y0) - 140) <= 3), "(" + y0 + " -> " + y1 + ")",
            // (Where it is in the room: raised into the open box above it, it is put in that box when let go.)
            "| let go: left where it was in the room:", ok(Math.hypot(r2[0] - r1[0], r2[1] - r1[1], r2[2] - r1[2]) < 0.005), "| now in box", m1.parent);
await shot("xr-2");
// Out.
const exit = keys.find((x) => x[0] === "exit")[1];
await js("__xr.primaryInputMode = 'controller'; 0"); await sleep(400);
await put([0.3, 1.0, -0.2]); await put(exit); await pinch(1); await pinch(0);
console.log("the panel's 'leave VR': out:", ok(await until("!vault.state().xr", 5000)));
console.log("the page's errors:", said.length ? said.slice(0, 5) : "none");
ws.close(); process.exit(0);
