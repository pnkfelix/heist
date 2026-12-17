// consender.mjs URL OUTDIR PORT GLB-BASE64-FILE: what vault has of consender's, in a real Chrome (consender.sh
// starts the vault and the browser): several chosen, grouped and collapsed; a script, its parameters looked up
// through the boxes above it, and a script that calls it; a token's value; colours by words; a box's text shown
// as a graph and as a 3D model; and a box's children as a stack of cards, by the `view` policy.
const [url, out, port, glbFile] = process.argv.slice(2);
const fs = await import("fs");
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const tab = await (await fetch("http://127.0.0.1:" + port + "/json/new?" + encodeURIComponent(url), { method: "PUT" })).json();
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
await cmd("Emulation.setDeviceMetricsOverride", { width: 1200, height: 760, deviceScaleFactor: 1, mobile: false });
const js = async (expr) => (await cmd("Runtime.evaluate", { expression: expr, returnByValue: true, awaitPromise: true })).result.value;
const get = async (expr) => JSON.parse(await js("JSON.stringify(" + expr + ")"));
const until = async (expr, ms) => { const end = Date.now() + ms; while (Date.now() < end) { if (await js(expr)) return true; await sleep(100); } return false; };
const shot = async (name) => { const p = await cmd("Page.captureScreenshot", { format: "png" }); fs.writeFileSync(out + "/" + name + ".png", Buffer.from(p.data, "base64")); };
const ok = (b) => (b ? "true" : "FALSE");
const st = () => get("vault.state()");
const box = (t) => get("vault.box('" + t + "')");
const mouse = (type, x, y, extra = {}) => cmd("Input.dispatchMouseEvent", { type, x, y, button: "left", buttons: type === "mouseReleased" ? 0 : 1, clickCount: 1, ...extra });
const clickAt = async (p, mods = 0) => { await mouse("mousePressed", p[0], p[1], { modifiers: mods }); await mouse("mouseReleased", p[0], p[1], { modifiers: mods }); await sleep(350); };
const click = async (title, mods = 0) => clickAt(await get("vault.at('" + title + "')"), mods);
const press = async (name) => clickAt(await get("(() => { const r = document.getElementById('" + name + "').getBoundingClientRect(); return [r.x + r.width / 2, r.y + r.height / 2]; })()"));
const send = async (...lines) => { await js(lines.map((l) => "vault.send(" + JSON.stringify(l) + ")").join("; ") + "; 0"); await sleep(450); };
// A box made in `parent`, named and given text: its number.
const make = async (parent, name, text, x, y, z) => {
  await send("a " + parent + " " + x + " " + y + " " + z);
  const kids = await get("vault.kidsOf(" + parent + ")"), b = await box(kids[kids.length - 1]);
  await send("n " + b.id + " " + encodeURIComponent(name), ...(text ? ["t " + b.id + " " + encodeURIComponent(text)] : []));
  return b.id;
};

console.log("the world shown:", ok(await until("window.vault && vault.state().shown === 3 && vault.state().frames > 0", 15000)));

// 1. Several chosen; grouped; collapsed.
await click("a"); await click("b", 2);
console.log("click, then Ctrl-click: two chosen:", ok((await get("vault.picked()")).sort().join() === "a,b"));
const wasA = await box("a");
await press("group");
const grouped = (await get("vault.kidsOf(0)")).find((t) => t.startsWith("group "));
let a1 = await box("a"), g = grouped ? await box(grouped) : null;
console.log("group: a new box round them (" + grouped + "), each where it was in the room:", ok(!!g && a1.parent === g.id && a1.x + g.x === wasA.x && a1.y + g.y === wasA.y));
await click(grouped); await press("collapse");
a1 = await box("a");
console.log("collapse: gone, and they are the world's again where they were:", ok((await box(grouped)) === null && a1.parent === 0 && a1.x === wasA.x && a1.y === wasA.y));
await press("select"); await click("a"); await click("b"); await click("c");
console.log("the select switch: each click adds one:", ok((await get("vault.picked()")).length === 3));
await click("c"); await press("select");
console.log("  and a click on one chosen takes it away:", ok((await get("vault.picked()")).sort().join() === "a,b"));
await shot("c-1-chosen");

// 2. A script: its words; its parameters looked up through the boxes above; a script that calls another.
const tools = await make(0, "tools", "", 60, 20, 60);
await send("s " + tools + " 900 380 300");
const dx = await make(tools, "dx", "50", 620, 40, 40); await send("o " + dx + " 0");
const mover = await make(tools, "mover", "nudge", 40, 40, 40); await send("s " + mover + " 240 200 200");
await make(mover, "script", "", 20, 20, 20);
const twice = await make(tools, "twice", "mover mover", 320, 40, 40); await send("s " + twice + " 240 200 200");
await make(twice, "script", "", 20, 20, 20);
await click("a");
let before = await box("a");
const knob = async (t) => { const p = await get("vault.knob('" + t + "')"); if (!p || p[1] < 110) throw new Error("the knob of " + t + " is not where it can be pressed: " + JSON.stringify(p)); return p; };
await clickAt(await knob("mover"));
let after = await box("a");
console.log("a script (its text `nudge`; `dx` 50 is in the box above it): its knob pressed moves what is chosen by 50:", ok(after.x === before.x + 50 && after.y === before.y),
            "| what is chosen stays chosen:", ok((await get("vault.picked()")).join() === "a"), JSON.stringify(await get("vault.picked()")));
before = after; await clickAt(await knob("twice")); after = await box("a");
console.log("a script whose words are another script's name, twice: moved by 100:", ok(after.x === before.x + 100));
const dy = await make(mover, "dx", "-20", 20, 120, 20); await send("o " + dy + " 0");
before = after; await clickAt(await knob("mover")); after = await box("a");
console.log("a `dx` of its own, nearer than the one above: that one is used (-20):", ok(after.x === before.x - 20));
await shot("c-2-scripts");

// 3. A token's value; colours by words, by a child, inherited.
console.log("a shut box of one word and nothing in it is a token (its name and value on it):", ok((await get("vault.look('dx')")).token));
const hue = (hex) => { const r = parseInt(hex.slice(1, 3), 16), gg = parseInt(hex.slice(3, 5), 16), b = parseInt(hex.slice(5, 7), 16); return r > gg && r > b ? "red" : gg > r && gg > b ? "green" : b > r && b > gg ? "blue" : "grey"; };
const plain = (await get("vault.look('b')")).colour;
const col = await make(0, "paint", "", 1020, 20, 60);
await send("p " + (await box("b")).id + " " + col + " 40 40 40");
await make(col, "backgroundColor", "deep blue", 200, 40, 40);
let look = await get("vault.look('b')");
console.log("a box with a child named backgroundColor, its text `deep blue`: what is in it is blue:", ok(hue(look.colour) === "blue"), "(" + plain + " -> " + look.colour + ")");
const red = await make(col, "backgroundColor", "red", 200, 160, 40);
look = await get("vault.look('b')");
console.log("a second, `red`: the two blended (purple: red and blue, little green):", ok((() => { const h = look.colour; return parseInt(h.slice(1, 3), 16) > parseInt(h.slice(3, 5), 16) && parseInt(h.slice(5, 7), 16) > parseInt(h.slice(3, 5), 16); })()), "(" + look.colour + ")");
await send("d " + red);
await shot("c-3-colours");

// 4. A box's text shown as a graph, and as a 3D model.
const gr = await make(0, "ring", "a-b b-c c-d d-a a-c", 1200, 420, 100); await send("s " + gr + " 420 380 380");
await make(gr, "render", "graph", 20, 20, 20); await send("o " + (await box("render")).id + " 0");
console.log("a child named render, its text `graph`: the box's text (edges) is drawn as a graph in it:", ok((await get("vault.look('ring')")).rendered === "graph"));
const glb = fs.readFileSync(glbFile, "utf8").trim();
const mo = await make(0, "solid", "", 1200, 20, 500); await send("s " + mo + " 420 380 380");
await js("vault.send('t " + mo + " ' + encodeURIComponent(" + JSON.stringify(glb) + ")); 0"); await sleep(500);
const rk = await make(mo, "render", "model", 20, 20, 20);
console.log("its text `model`, the box's text a Heist program's #Lglb literal: the model is loaded and shown in it:",
            ok(await until("vault.look('solid') && vault.look('solid').rendered === 'model'", 8000)), JSON.stringify(await get("vault.renders()")));
await shot("c-4-render");

// 5. Not in space: a stack of cards, by the `view` policy.
console.log("as it is, on a wide page: no cards:", ok((await get("vault.cards()")).length === 0));
const vw = await make(tools, "view", "list", 620, 160, 40);
await until("vault.cards().length > 0", 5000);
let cards = await get("vault.cards()");
console.log("a child named view, its text `list`: that box's children are a stack of cards, in their order:", ok(cards.length === (await get("vault.kidsOf(" + tools + ")")).length), "(" + cards.join(", ") + ")");
const first = await get("vault.at('" + cards[0] + "')"), third = await get("vault.at('" + cards[2] + "')");
await mouse("mousePressed", first[0], first[1]);
for (let i = 1; i <= 8; i++) await mouse("mouseMoved", first[0], first[1] + ((third[1] - first[1]) * i) / 8);
await mouse("mouseReleased", first[0], third[1]); await sleep(500);
await until("vault.cards()[0] !== " + JSON.stringify(cards[0]), 4000);
const reordered = await get("vault.cards()");
console.log("the first card dragged down to the third's place: it is the third, and nothing moved in space:", ok(reordered[2] === cards[0] && reordered[0] === cards[1]), "(" + reordered.join(", ") + ")");
await shot("c-5-cards");
await send("t " + vw + " space");
console.log("its text `space`: no cards:", ok(await until("vault.cards().length === 0", 5000)));
await send("d " + vw);
await cmd("Emulation.setDeviceMetricsOverride", { width: 600, height: 760, deviceScaleFactor: 1, mobile: false }); await sleep(600);
await until("vault.cards().length > 0", 5000);
console.log("with nothing said, on a narrow page (600 across): the world's children are cards:", ok((await get("vault.cards()")).length === (await get("vault.kidsOf(0)")).length));
await shot("c-6-narrow");
await cmd("Emulation.setDeviceMetricsOverride", { width: 1200, height: 760, deviceScaleFactor: 1, mobile: false }); await sleep(600);
console.log("wide again: in space:", ok(await until("vault.cards().length === 0", 5000)));
console.log("the page's errors:", said.length ? said.slice(0, 5) : "none");
ws.close(); process.exit(0);
