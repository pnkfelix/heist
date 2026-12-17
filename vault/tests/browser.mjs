// browser.mjs URL OUTDIR PORT: vault's page in a real Chrome, by its DevTools protocol (browser.sh starts
// everything): the world shown, a box chosen, moved, sized, put in another, shut, named and added with a real
// mouse and keys, each change read back from the page (which has it from the server), undo, and a second page
// that sees the same world. A screen of each step is written to OUTDIR.
const [url, out, port] = process.argv.slice(2);
const fs = await import("fs");
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
async function page(width, height) {
  const tab = await (await fetch("http://127.0.0.1:" + port + "/json/new?" + encodeURIComponent(url), { method: "PUT" })).json();
  const ws = new WebSocket(tab.webSocketDebuggerUrl);
  let id = 0; const waiting = new Map(); const said = [];
  ws.onmessage = (e) => {
    const m = JSON.parse(e.data);
    if (m.id && waiting.has(m.id)) { waiting.get(m.id)(m.result); waiting.delete(m.id); }
    if (m.method === "Runtime.exceptionThrown") said.push("exception: " + JSON.stringify(m.params.exceptionDetails).slice(0, 300));
    if (m.method === "Runtime.consoleAPICalled" && m.params.type === "error") said.push("error: " + m.params.args.map((a) => a.value || a.description).join(" ").slice(0, 240));
  };
  await new Promise((r) => (ws.onopen = r));
  const cmd = (method, params = {}) => new Promise((r) => { waiting.set(++id, r); ws.send(JSON.stringify({ id, method, params })); });
  await cmd("Runtime.enable");
  await cmd("Emulation.setDeviceMetricsOverride", { width, height, deviceScaleFactor: 1, mobile: false });
  const js = async (expr) => (await cmd("Runtime.evaluate", { expression: expr, returnByValue: true })).result.value;
  const get = async (expr) => JSON.parse(await js("JSON.stringify(" + expr + ")"));
  const shot = async (name) => { const p = await cmd("Page.captureScreenshot", { format: "png" }); fs.writeFileSync(out + "/" + name + ".png", Buffer.from(p.data, "base64")); };
  const until = async (expr, ms) => { const end = Date.now() + ms; while (Date.now() < end) { if (await js(expr)) return true; await sleep(100); } return false; };
  const mouse = (type, x, y, extra = {}) => cmd("Input.dispatchMouseEvent", { type, x, y, button: "left", buttons: type === "mouseReleased" ? 0 : 1, clickCount: 1, ...extra });
  const click = async (x, y) => { await mouse("mousePressed", x, y); await mouse("mouseReleased", x, y); await sleep(350); };
  const dbl = async (x, y) => { await mouse("mousePressed", x, y); await mouse("mouseReleased", x, y); await mouse("mousePressed", x, y, { clickCount: 2 }); await mouse("mouseReleased", x, y, { clickCount: 2 }); await sleep(450); };
  const drag = async (x, y, dx, dy) => {
    await mouse("mousePressed", x, y);
    for (let i = 1; i <= 8; i++) await mouse("mouseMoved", x + dx * i / 8, y + dy * i / 8);
    await mouse("mouseReleased", x + dx, y + dy); await sleep(500);
  };
  const type = async (text) => { for (const ch of text) await cmd("Input.dispatchKeyEvent", { type: "char", text: ch }); };
  const key = async (k, code, vk, mods = 0) => { await cmd("Input.dispatchKeyEvent", { type: "keyDown", key: k, code, windowsVirtualKeyCode: vk, modifiers: mods }); await cmd("Input.dispatchKeyEvent", { type: "keyUp", key: k, code, modifiers: mods }); };
  const press = async (id) => { const b = await get("(() => { const r = document.getElementById('" + id + "').getBoundingClientRect(); return [r.x + r.width / 2, r.y + r.height / 2]; })()"); await click(b[0], b[1]); };
  return { js, get, shot, until, click, dbl, drag, type, key, press, said, close: () => ws.close() };
}
const p = await page(1100, 720);
const ok = (b) => (b ? "true" : "FALSE");
const st = () => p.get("vault.state()");
console.log("the world shown (its two boxes; the one inside the other too):", ok(await p.until("window.vault && vault.state().shown === 2 && vault.state().frames > 0", 15000)));
await p.shot("1-first");
// Choose the open box by its name, and move it.
let at = await p.get("vault.at('notes')"), was = await p.get("vault.box('notes')");
await p.drag(at[0], at[1], 120, -40);
let now = await p.get("vault.box('notes')");
console.log("dragged by its name: moved:", ok(now.x !== was.x || now.y !== was.y), "| chosen:", ok((await st()).chosen === now.id), "| its size the same:", ok(now.w === was.w));
at = await p.get("vault.corner()"); was = now;
await p.drag(at[0], at[1], 60, -30);
now = await p.get("vault.box('notes')");
console.log("dragged by its corner: sized:", ok(now.w !== was.w || now.h !== was.h), "| its place the same:", ok(now.x === was.x && now.y === was.y));
// What is in a box is cut by its walls; what is in the space we are in is not.
console.log("cut by walls: the box inside by", await p.get("vault.clipped('idea')"), "planes, the box in the open by", await p.get("vault.clipped('notes')"));
// The token inside it, dragged out: put in the space we are in.
at = await p.get("vault.at('idea')"); was = await p.get("vault.box('idea')");
await p.drag(at[0], at[1], 300, 60);
now = await p.get("vault.box('idea')");
console.log("a token dragged out of its box: its parent was", was.parent, "and is", now.parent, ok(now.parent === 0));
at = await p.get("vault.at('idea')");
await p.dbl(at[0], at[1]);
console.log("double click on a token: open:", ok((await p.get("vault.box('idea')")).open));
await p.press("open");
console.log("the shut button: a token again:", ok(!(await p.get("vault.box('idea')")).open));
await p.press("name"); await p.key("a", "KeyA", 65, 2); await p.type("plan"); await p.key("Enter", "Enter", 13);
await sleep(400);
console.log("renamed with the keys:", ok((await p.get("vault.box('plan')")) !== null));
const before = (await st()).boxes;
await p.press("add"); await sleep(300);
console.log("+ box: one more:", ok((await st()).boxes === before + 1));
await p.shot("2-changed");
await p.press("undo"); await p.press("undo");
console.log("undo twice: the name again:", ok((await p.get("vault.box('idea')")) !== null));
await p.press("redo");
console.log("redo: the name:", ok((await p.get("vault.box('plan')")) !== null));
// Into a box: its space is the surroundings; and out.
at = await p.get("vault.at('notes')"); await p.click(at[0], at[1]);
const notes = (await p.get("vault.box('notes')")).id;
await p.js("vault.send('a " + notes + " 60 60 60'); vault.send('a " + notes + " 500 60 60'); 0"); await sleep(400);
await p.press("enter"); await sleep(400);
let s1 = await st();
let inside = await p.get("vault.kidsOf(" + notes + ")");
console.log("enter: the space we are in is that box:", ok(s1.here === notes), "| what is in it is shown in the open:", ok(s1.shown === inside.length), "| cut by", await p.get("vault.clipped('" + inside[0] + "')"), "planes");
await p.shot("3-inside");
// Its children say how it is: a child named scale, a child named arrows.
await p.js("vault.send('a " + notes + " 60 400 60'); 0"); await sleep(300);
inside = await p.get("vault.kidsOf(" + notes + ")");
const cfg = await p.get("vault.box('" + inside[inside.length - 1] + "')"), far = inside[1];
const where = await p.get("vault.room('" + far + "')");
await p.js("vault.send('n " + cfg.id + " scale'); vault.send('t " + cfg.id + " 0.5'); 0"); await sleep(400);
const where2 = await p.get("vault.room('" + far + "')");
console.log("a child named scale, its text 0.5: what is in the box is half as far from its corner:", ok(Math.abs(where2[0] / where[0] - 0.5) < 0.02), "(" + Math.round(where[0]) + " -> " + Math.round(where2[0]) + ")");
await p.js("vault.send('n " + cfg.id + " arrows'); vault.send('t " + cfg.id + " shown'); 0"); await sleep(400);
console.log("named arrows, its text shown: arrows from each child to the next:", await p.get("vault.arrows()"), ok((await p.get("vault.arrows()")) === inside.length - 1));
await p.press("leave"); await sleep(400);
console.log("leave: back in the world:", ok((await st()).here === 0), "| the box left is chosen:", ok((await st()).chosen === notes));
// An alias: a window onto the box chosen; what is in that box is drawn in it too.
const drawnBefore = (await st()).drawn;
await p.press("alias"); await sleep(400);
const s2 = await st();
const aliases = (await p.get("vault.kidsOf(0)")).filter((x) => x.startsWith("to "));
console.log("alias: a window onto it (" + aliases.join(", ") + "), drawn with what the first holds:", ok(aliases.length === 1 && s2.drawn === drawnBefore + 1 + inside.length), "(drawn", drawnBefore, "->", s2.drawn + ")");
await p.shot("4-alias");
// It is a portal: the other box's space seen through its outline, cut only by the walls looked in through.
const doors = await p.get("vault.portals()");
console.log("the alias is a portal onto notes: what is in notes is seen through it:", ok(doors.length === 1 && doors[0].through.length === inside.length),
            "| cut by the", doors[0].walls, "walls the eye looks in through (not all six):", ok(doors[0].walls >= 1 && doors[0].walls <= 3));
// Through it: into the box it names. Leave goes to that box's own surroundings; Back goes back where we were.
at = await p.get("vault.at('" + aliases[0] + "')"); await p.click(at[0], at[1]);
await p.press("enter"); await sleep(400);
console.log("entered through the portal: in notes:", ok((await st()).here === notes), "| the trail:", (await p.get("vault.trail()")).join(" > "), "| the address:", await p.js("location.hash"));
await p.shot("4b-through");
await p.press("back"); await sleep(500);
console.log("back: where we were:", ok((await st()).here === 0), "| the trail:", (await p.get("vault.trail()")).join(" > "));
await p.js("history.forward(); 0"); await sleep(500);
console.log("the browser's Forward: in notes again:", ok((await st()).here === notes));
await p.js("history.back(); 0"); await sleep(500);
console.log("the browser's Back: in the world:", ok((await st()).here === 0));
at = await p.get("vault.at('notes')"); await p.click(at[0], at[1]);
// Turning: only where a child named turn says free.
console.log("no turning ring as it is:", ok((await p.get("vault.corner(true)")) === null));
await p.js("vault.send('a 0 1300 700 60'); 0"); await sleep(300);
const top = await p.get("vault.kidsOf(0)"), tb = await p.get("vault.box('" + top[top.length - 1] + "')");
await p.js("vault.send('n " + tb.id + " turn'); vault.send('t " + tb.id + " free'); 0"); await sleep(400);
at = await p.get("vault.at('notes')"); await p.click(at[0], at[1]);
const ring = await p.get("vault.corner(true)");
console.log("a child of the world named turn, its text free: the box chosen has a ring:", ok(ring !== null));
if (ring) { was = await p.get("vault.box('notes')"); await p.drag(ring[0], ring[1], 90, 0); now = await p.get("vault.box('notes')"); console.log("  the ring dragged: turned about its upright:", ok(now.ry !== was.ry), "(" + now.ry + " degrees)"); }
await p.shot("5-turned");
// A second page: the same world; it follows the first's choice (for words given from a desk to a headset's box).
const q = await page(900, 600);
await q.until("window.vault && vault.state().shown > 0 && vault.state().agents.length === 2", 10000);
console.log("a second page: the same version:", ok((await q.get("vault.state()")).version === (await st()).version), "| each knows of two agents:", ok((await st()).agents.length === 2));
await q.js("document.getElementById('follow').selectedIndex = 1; document.getElementById('follow').dispatchEvent(new Event('change')); 0");
at = await p.get("vault.at('plan')"); await p.click(at[0], at[1]); await sleep(500);
console.log("  it follows the first: what the first chooses is chosen there:", ok((await q.get("vault.state()")).chosen === (await st()).chosen && (await st()).chosen > 0));
await q.press("text"); await q.type("said from the desk"); await q.key("Enter", "Enter", 13, 2); await sleep(500);
console.log("  words typed there are the box's:", ok((await p.get("vault.box('plan')")).text === "said from the desk"));
await q.shot("6-second-page");
console.log("the pages' errors:", p.said.concat(q.said).length ? p.said.concat(q.said).slice(0, 4) : "none");
p.close(); q.close(); process.exit(0);
