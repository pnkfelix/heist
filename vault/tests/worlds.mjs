// worlds.mjs URL-A URL-B OUTDIR PORT: portals by address, in a real Chrome (worlds.sh starts two vaults and the
// browser). In the page of world A: a box made a portal to a box of A by its names; a box made a portal to a box
// of world B by B's address; B's box seen through it; a change made in B (by a program, as an agent) seen
// through it at once; through it, into B, where a new box is B's; and back to A.
const [urlA, urlB, out, port] = process.argv.slice(2);
const fs = await import("fs");
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const tab = await (await fetch("http://127.0.0.1:" + port + "/json/new?" + encodeURIComponent(urlA), { method: "PUT" })).json();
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
await cmd("Runtime.enable");
await cmd("Emulation.setDeviceMetricsOverride", { width: 1100, height: 720, deviceScaleFactor: 1, mobile: false });
const js = async (expr) => (await cmd("Runtime.evaluate", { expression: expr, returnByValue: true, awaitPromise: true })).result.value;
const get = async (expr) => JSON.parse(await js("JSON.stringify(" + expr + ")"));
const until = async (expr, ms) => { const end = Date.now() + ms; while (Date.now() < end) { if (await js(expr)) return true; await sleep(100); } return false; };
const shot = async (name) => { const p = await cmd("Page.captureScreenshot", { format: "png" }); fs.writeFileSync(out + "/" + name + ".png", Buffer.from(p.data, "base64")); };
const ok = (b) => (b ? "true" : "FALSE");
const st = () => get("vault.state()");
const press = async (name) => { const b = await get("(() => { const r = document.getElementById('" + name + "').getBoundingClientRect(); return [r.x + r.width / 2, r.y + r.height / 2]; })()");
  await cmd("Input.dispatchMouseEvent", { type: "mousePressed", x: b[0], y: b[1], button: "left", buttons: 1, clickCount: 1 });
  await cmd("Input.dispatchMouseEvent", { type: "mouseReleased", x: b[0], y: b[1], button: "left", buttons: 0, clickCount: 1 }); await sleep(400); };
const click = async (title) => { const b = await get("vault.at('" + title + "')");
  await cmd("Input.dispatchMouseEvent", { type: "mousePressed", x: b[0], y: b[1], button: "left", buttons: 1, clickCount: 1 });
  await cmd("Input.dispatchMouseEvent", { type: "mouseReleased", x: b[0], y: b[1], button: "left", buttons: 0, clickCount: 1 }); await sleep(400); };
const type = async (text) => { await cmd("Input.insertText", { text }); };
const enterKey = async () => { await cmd("Input.dispatchKeyEvent", { type: "keyDown", key: "Enter", code: "Enter", windowsVirtualKeyCode: 13 }); await cmd("Input.dispatchKeyEvent", { type: "keyUp", key: "Enter", code: "Enter" }); await sleep(600); };

console.log("world A shown:", ok(await until("window.vault && vault.state().shown === 4 && vault.state().frames > 0", 15000)));
// A portal within the world, by names: the box `near` made a door to /notes.
await click("near"); await press("portal"); await type("/notes"); await enterKey();
let doors = await get("vault.portals()");
console.log("'near' made a portal to /notes (by its button, typed): a door, and what notes holds is seen through it:", ok(doors.length === 1 && doors[0].of === "near" && doors[0].through.join() === "idea"),
            "| it has a child named portal:", ok((await get("vault.kidsOf(vault.box('near').id)")).includes("portal")));
// A portal to another world: the box `door` made a door to B's address, at its box `far`.
await click("door"); await press("portal"); await type(urlB + "#/far"); await enterKey();
console.log("'door' made a portal to another vault's address: that world is joined:", ok(await until("vault.worlds().length === 2 && vault.worlds()[1][1] === 'connected' && vault.worlds()[1][2] > 0", 8000)), JSON.stringify(await get("vault.worlds()")));
await sleep(500);
doors = await get("vault.portals()");
const far = doors.find((d) => d.of === "door");
console.log("  what B's box holds is seen through it, from A:", ok(!!far && far.through.join() === "treasure"));
await shot("worlds-1");
// A change in B, made there by a program: seen through the portal without anything done here.
const b = new WebSocket(urlB.replace("http://", "ws://").replace("/?t=", "/ws?t="));
await new Promise((r) => (b.onopen = r));
let worldB = null; b.onmessage = (e) => { const m = JSON.parse(e.data); if (m.t === "world") worldB = m; };
await sleep(300);
const farId = worldB.boxes.find((x) => x.title === "far").id;
b.send("i a%20program"); b.send("a " + farId + " 300 60 60"); await sleep(700);
doors = await get("vault.portals()");
console.log("  a box added in B by a program: seen through the portal at once:", ok(doors.find((d) => d.of === "door").through.length === 2));
// Through it: into B. What is done now is done in B.
await click("door"); await press("enter"); await sleep(600);
let s = await st();
console.log("entered through the door: in B's world:", ok((await get("vault.worlds()"))[1][3] === true), "| the trail:", (await get("vault.trail()")).join(" > "), "| status:", await js("document.getElementById('status').textContent"));
const before = worldB.boxes.length;
await press("add"); await sleep(600);
console.log("  + box there: a box of B's, not A's:", ok(worldB.boxes.length === before + 1 && (await get("vault.worlds()"))[0][2] === 7), "(A has " + (await get("vault.worlds()"))[0][2] + " boxes, B " + worldB.boxes.length + ")");
await shot("worlds-2");
// Back: in A again.
await press("back"); await sleep(600);
console.log("back: in A's world again:", ok((await get("vault.worlds()"))[0][3] === true && (await st()).here === 0), "| the trail:", (await get("vault.trail()")).join(" > "));
await js("history.forward(); 0"); await sleep(600);
console.log("the browser's Forward: in B again:", ok((await get("vault.worlds()"))[1][3] === true));
await js("history.back(); 0"); await sleep(600);
// A door that leads nowhere says so.
await js("vault.send('t ' + vault.box('near').id + ' ' + encodeURIComponent('/no such box')); 0"); await sleep(500);
console.log("a door to a name that is not there: no portal, and it says so:", ok((await get("vault.portals()")).every((d) => d.of !== "near")));
console.log("the page's errors:", said.length ? said.slice(0, 5) : "none");
b.close(); ws.close(); process.exit(0);
