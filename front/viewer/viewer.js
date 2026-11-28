// viewer.js: Heist's viewer of a 3D model, as an element a page puts where it likes:
//
//   <heist-model src="/model/3?t=..."></heist-model>
//
// `src` is the address of a binary glTF file (.glb). The element shows it with three.js (front/viewer/three, kept in
// the repository: nothing is fetched from elsewhere), lit, on the page's own panel colour, and its reader moves
// round it:
//   drag                      orbit
//   right drag, or shift drag pan
//   wheel, or pinch           nearer or further, towards the pointer
//   double click, or Fit      the whole model in view again
// `src` given again (another address): the new model is fetched and put in the old one's place, and the view is
// kept: an update does not move the reader. With the attribute `merge`, a model whose scene has the name of one
// already shown by an earlier `merge` element is put in that element instead, and this one goes away: so a
// program that writes a model of one name again and again is one picture that changes.
//
// What a page or a test can ask: `state` ("loading", "ready", "error", "no-webgl", "asleep"), also the attribute
// `data-state`; `view()`, the camera's place and what it looks at; `fit()`.
//
// A browser allows a page only so many WebGL pictures at once. An element out of view may be put to sleep (its
// renderer given up, its model and view kept) and wakes when it is seen again.
//
// Where the browser has Apple's <model> element, a button offers the system's own viewer: the scene is written
// as USDZ here (three's exporter) and given to a <model>. Not seen working: no such browser was to hand.
import * as THREE from "three";
import { OrbitControls } from "three/addons/controls/OrbitControls.js";
import { GLTFLoader } from "three/addons/loaders/GLTFLoader.js";

const awake = new Set();          // elements that hold a renderer
const MOST_AWAKE = 8;
const merged = new Map();         // a scene's name -> the `merge` element that shows it

const sheet = `
:host { display: block; position: relative; overflow: hidden; background: #fbfbf8; color: #1f2430; border-radius: 8px;
        font: 12px/16px "DejaVu Sans Mono", Menlo, Consolas, monospace; min-height: 120px; touch-action: none; outline: none; }
:host(:focus-visible) { box-shadow: 0 0 0 2px #2f5fd0 inset; }
canvas, model { position: absolute; left: 0; top: 0; width: 100%; height: 100%; display: block; }
canvas { cursor: grab; } canvas:active { cursor: grabbing; }
#name { position: absolute; left: 10px; top: 6px; pointer-events: none; font-size: 13px; }
#bar { position: absolute; right: 6px; top: 4px; display: flex; gap: 4px; }
button { font: inherit; color: inherit; background: #eef1f6; border: 1px solid #c9ccd3; border-radius: 6px; padding: 2px 8px; cursor: pointer; }
button:hover { background: #dfe8fb; }
#help { position: absolute; left: 10px; bottom: 5px; right: 10px; pointer-events: none; color: #5b6270; font-size: 11px;
        white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
#note { position: absolute; left: 0; right: 0; top: 40%; text-align: center; padding: 0 12px; color: #5b6270; white-space: normal; }
#note.bad { color: #a15c00; }
`;

class HeistModel extends HTMLElement {
  static get observedAttributes() { return ["src"]; }

  constructor() {
    super();
    this.state = "loading";
    this.root = this.attachShadow({ mode: "open" });
    this.root.innerHTML = "<style>" + sheet + "</style><canvas part='canvas'></canvas><div id='name'></div>"
      + "<div id='bar'><button id='fit' title='The whole model in view'>Fit</button></div>"
      + "<div id='note'>loading</div><div id='help'>drag: orbit | right or shift drag: pan | wheel: zoom | double click: fit</div>";
    this.canvas = this.root.querySelector("canvas");
    this.note = this.root.getElementById("note");
    this.scene = new THREE.Scene();
    this.camera = new THREE.PerspectiveCamera(40, 1, 0.01, 1000);
    this.camera.position.set(3, 2, 4);
    this.scene.add(new THREE.HemisphereLight(0xffffff, 0x8a8f99, 1.1));
    this.lamp = new THREE.DirectionalLight(0xffffff, 1.3);
    this.camera.add(this.lamp); this.lamp.position.set(1, 2, 3); this.scene.add(this.camera);
    this.model = null; this.loaded = ""; this.fitted = false; this.dirty = true; this.seen = false; this.token = 0;
    this.root.getElementById("fit").addEventListener("click", () => { this.fit(); this.focus(); });
    this.canvas.addEventListener("dblclick", () => this.fit());
    // The mouse and the wheel here are the model's, not the page's round it.
    // (Not the pointer's letting go or moving: the controls listen for those on the document.)
    for (const name of ["mousedown", "mouseup", "click", "dblclick", "wheel", "contextmenu", "pointerdown", "keydown"])
      this.addEventListener(name, (e) => { e.stopPropagation(); if (name === "contextmenu") e.preventDefault(); });
    this.addEventListener("keydown", (e) => {
      const step = 0.12, c = this.controls; if (!c) return;
      const turn = (around, over) => {
        const offset = this.camera.position.clone().sub(c.target), s = new THREE.Spherical().setFromVector3(offset);
        s.theta += around; s.phi = Math.max(0.05, Math.min(Math.PI - 0.05, s.phi + over));
        this.camera.position.copy(c.target).add(new THREE.Vector3().setFromSpherical(s)); this.dirty = true;
      };
      if (e.key === "ArrowLeft") turn(-step, 0); else if (e.key === "ArrowRight") turn(step, 0);
      else if (e.key === "ArrowUp") turn(0, -step); else if (e.key === "ArrowDown") turn(0, step);
      else if (e.key === "+" || e.key === "=") this.zoomBy(0.85); else if (e.key === "-") this.zoomBy(1 / 0.85);
      else if (e.key === "f" || e.key === "0") this.fit(); else return;
      e.preventDefault();
    });
  }

  connectedCallback() {
    if (!this.hasAttribute("tabindex")) this.tabIndex = 0;
    this.sizes = new ResizeObserver(() => { this.dirty = true; });
    this.sizes.observe(this);
    this.sight = new IntersectionObserver((es) => {
      this.seen = es[es.length - 1].isIntersecting;
      if (this.seen) this.wake();
    });
    this.sight.observe(this);
    if (this.getAttribute("src")) this.load(this.getAttribute("src"));
  }

  disconnectedCallback() {
    if (this.sizes) this.sizes.disconnect();
    if (this.sight) this.sight.disconnect();
    this.sleep();
    for (const [name, el] of merged) if (el === this) merged.delete(name);
  }

  attributeChangedCallback(name, was, now) {
    if (name === "src" && now && now !== was && this.isConnected) this.load(now);
  }

  setState(state, text, bad) {
    this.state = state; this.dataset.state = state;
    this.note.textContent = text || ""; this.note.className = bad ? "bad" : "";
    this.note.style.display = text ? "" : "none";
  }

  // The model at `src` fetched, and put in the place of the one shown (or of another element's: `merge`).
  load(src) {
    const mine = ++this.token;
    if (!this.model) this.setState("loading", "loading");
    new GLTFLoader().load(src, (gltf) => {
      if (mine !== this.token) return;                      // a later `src` came first
      // The scene's name as the file has it (the loader's own copy has its spaces made underscores).
      const json = gltf.parser && gltf.parser.json, said = json && json.scenes && json.scenes[json.scene || 0];
      const name = (said && said.name) || "";
      if (this.hasAttribute("merge") && name) {
        const first = merged.get(name);
        if (first && first !== this && first.isConnected) { first.show(gltf.scene, name); this.remove(); return; }
        merged.set(name, this);
      }
      this.show(gltf.scene, name);
    }, undefined, (err) => {
      if (mine !== this.token) return;
      this.setState("error", "This model could not be read" + (err && err.message ? ": " + err.message : "."), true);
      this.dispatchEvent(new CustomEvent("model-error"));
    });
  }

  show(object, name) {
    if (this.model) {
      this.scene.remove(this.model);
      this.model.traverse((o) => { if (o.geometry) o.geometry.dispose(); if (o.material) [].concat(o.material).forEach((m) => m.dispose()); });
    }
    this.model = object; this.scene.add(object);
    this.root.getElementById("name").textContent = name;
    this.shown = (this.shown || 0) + 1; this.dataset.shown = String(this.shown);
    if (!this.fitted) this.fit();                           // only the first: an update keeps the reader's view
    this.dirty = true;
    if (this.state !== "no-webgl") this.setState(this.renderer ? "ready" : "asleep", "");
    if (this.seen) this.wake();
    this.dispatchEvent(new CustomEvent("model-shown", { detail: { name } }));
  }

  // The whole model in view, from where the camera is (or from the first view).
  fit() {
    if (!this.model) return;
    const box = new THREE.Box3().setFromObject(this.model);
    if (box.isEmpty()) return;
    const ball = box.getBoundingSphere(new THREE.Sphere()), r = Math.max(ball.radius, 1e-6);
    const target = this.controls ? this.controls.target : (this.target || (this.target = new THREE.Vector3()));
    const way = this.camera.position.clone().sub(target);
    if (way.lengthSq() < 1e-12) way.set(3, 2, 4);
    const aspect = Math.max(0.2, this.camera.aspect), half = THREE.MathUtils.degToRad(this.camera.fov / 2);
    const far = r / Math.sin(Math.min(half, Math.atan(Math.tan(half) * aspect))) * 1.08;
    target.copy(ball.center);
    this.camera.position.copy(ball.center).add(way.normalize().multiplyScalar(far));
    this.camera.near = Math.max(far / 500, r / 1000); this.camera.far = far * 50 + r * 50; this.camera.updateProjectionMatrix();
    if (this.controls) { this.controls.minDistance = r / 50; this.controls.maxDistance = far * 20; this.controls.update(); }
    this.radius = r; this.fitted = true; this.dirty = true;
  }

  zoomBy(factor) {
    const c = this.controls; if (!c) return;
    const offset = this.camera.position.clone().sub(c.target).multiplyScalar(factor);
    const d = Math.max(c.minDistance, Math.min(c.maxDistance, offset.length()));
    this.camera.position.copy(c.target).add(offset.setLength(d)); this.dirty = true;
  }

  // Where the camera is and what it looks at: for a page that keeps a view, and for tests.
  view() {
    const t = this.controls ? this.controls.target : (this.target || new THREE.Vector3());
    return { position: this.camera.position.toArray(), target: t.toArray(), distance: this.camera.position.distanceTo(t) };
  }

  // A renderer of its own taken (if the browser gives one), and drawing begun.
  wake() {
    if (this.renderer || this.state === "no-webgl") return;
    if (awake.size >= MOST_AWAKE) {
      // One out of view gives its up; if all are in view, this one waits.
      const other = Array.from(awake).find((el) => !el.seen);
      if (!other) { if (this.model) this.setState("asleep", "Too many models in view at once: scroll, and this one wakes."); return; }
      other.sleep();
    }
    try {
      this.renderer = new THREE.WebGLRenderer({ canvas: this.canvas, antialias: true, alpha: false, powerPreference: "default" });
    } catch (e) {
      this.renderer = null;
      this.setState("no-webgl", "This browser gave no WebGL, so the model cannot be shown here.", true);
      return;
    }
    this.renderer.setClearColor(0xfbfbf8, 1);
    this.canvas.addEventListener("webglcontextlost", this.lost = (e) => { e.preventDefault(); this.sleep(); if (this.seen) setTimeout(() => this.wake(), 300); });
    const target = this.controls ? this.controls.target.clone() : (this.target || new THREE.Vector3());
    this.controls = new OrbitControls(this.camera, this.canvas);
    this.controls.target.copy(target);
    this.controls.enableDamping = true; this.controls.dampingFactor = 0.12;
    this.controls.zoomToCursor = true; this.controls.screenSpacePanning = true;
    if (this.radius) { this.controls.minDistance = this.radius / 50; this.controls.maxDistance = this.radius * 60; }
    this.controls.addEventListener("change", () => { this.dirty = true; });
    this.controls.addEventListener("start", () => this.focus({ preventScroll: true }));
    awake.add(this);
    if (this.model) this.setState("ready", "");
    this.dirty = true;
    const frame = () => {
      if (!this.renderer) return;
      this.frameId = requestAnimationFrame(frame);
      this.controls.update();
      const w = this.clientWidth, h = this.clientHeight;
      if (w < 1 || h < 1) return;
      const ratio = Math.min(window.devicePixelRatio || 1, 2);
      if (this.width !== w || this.height !== h || this.ratio !== ratio) {
        this.width = w; this.height = h; this.ratio = ratio;
        this.renderer.setPixelRatio(ratio); this.renderer.setSize(w, h, false);
        this.camera.aspect = w / h; this.camera.updateProjectionMatrix(); this.dirty = true;
      }
      if (this.dirty) { this.dirty = false; this.renderer.render(this.scene, this.camera); this.frames = (this.frames || 0) + 1; }
    };
    frame();
  }

  // The renderer given up; the model and the view kept.
  sleep() {
    if (!this.renderer) return;
    cancelAnimationFrame(this.frameId);
    this.target = this.controls.target.clone();
    this.controls.dispose(); this.controls = null;
    if (this.lost) this.canvas.removeEventListener("webglcontextlost", this.lost);
    this.renderer.dispose(); this.renderer.forceContextLoss(); this.renderer = null;
    this.width = 0;
    // A canvas that has lost its context gives no other: a new one for the next waking.
    const fresh = this.canvas.cloneNode(false);
    fresh.addEventListener("dblclick", () => this.fit());
    this.canvas.replaceWith(fresh); this.canvas = fresh;
    awake.delete(this);
    if (this.state === "ready") this.setState("asleep", "");
  }

  // Apple's <model>, where the browser has it: the scene as USDZ, shown by the system's viewer; and back.
  async system() {
    const { USDZExporter } = await import("three/addons/exporters/USDZExporter.js");
    const bytes = await new USDZExporter().parseAsync(this.model);
    const el = document.createElement("model");
    el.setAttribute("interactive", "");
    const source = document.createElement("source");
    source.src = URL.createObjectURL(new Blob([bytes], { type: "model/vnd.usdz+zip" })); source.type = "model/vnd.usdz+zip";
    el.appendChild(source);
    this.sleep(); this.canvas.style.display = "none"; this.root.insertBefore(el, this.canvas); this.systemEl = el;
  }
  webgl() {
    if (this.systemEl) { this.systemEl.remove(); this.systemEl = null; }
    this.canvas.style.display = ""; if (this.seen) this.wake();
  }
}

customElements.define("heist-model", HeistModel);

// The button for the system's viewer, only where there is one.
if ("HTMLModelElement" in window) {
  const made = HeistModel.prototype.connectedCallback;
  HeistModel.prototype.connectedCallback = function () {
    made.call(this);
    if (this.root.getElementById("system")) return;
    const b = document.createElement("button"); b.id = "system"; b.textContent = "System viewer"; b.title = "Shown by this system's own viewer (as USDZ)";
    b.addEventListener("click", () => {
      if (this.systemEl) { this.webgl(); b.textContent = "System viewer"; }
      else if (this.model) this.system().then(() => { b.textContent = "Back"; }, () => { b.textContent = "System viewer (failed)"; });
    });
    this.root.getElementById("bar").appendChild(b);
  };
}
