import * as THREE from "three";
import {GLTFLoader} from "three/addons/loaders/GLTFLoader.js";
import {OrbitControls} from "three/addons/controls/OrbitControls.js";

const status = document.querySelector("#status");
const controls = {
  play: document.querySelector("#play"),
  mode: document.querySelector("#mode"),
  world: document.querySelector("#world"),
};
const requestedMode = new URLSearchParams(location.search).get("view");
if (requestedMode === "detail") controls.mode.value = "detail";
let playing = true;
let fullMesh;
const format = new Intl.NumberFormat();
const focus = new THREE.Vector3();
const pos = new THREE.Vector3();
const quat = new THREE.Quaternion();
const otherQuat = new THREE.Quaternion();
const scale = new THREE.Vector3(1, 1, 1);
const transform = new THREE.Matrix4();

async function fetchData(path) {
  const response = await fetch(path);
  if (!response.ok) throw new Error(`Could not load ${path}`);
  return response;
}

class Replay {
  constructor(run, index, rig) {
    this.run = run;
    this.index = index;
    this.rig = rig;
    this.cache = new Map();
    this.current = 0;
    this.time = 0;
    this.clip = null;
    this.pending = false;

    this.element = document.querySelector("#run").content.firstElementChild.cloneNode(true);
    document.querySelector("#runs").append(this.element);
    this.element.querySelector("h2").textContent = run.title;
    this.viewport = this.element.querySelector(".viewport");
    this.seek = this.element.querySelector(".seek");
    this.seek.max = Math.max(0, run.entries.length - 1);
    this.seek.addEventListener("input", () => this.select(Number(this.seek.value)).catch(showError));

    this.renderer = new THREE.WebGLRenderer({antialias: true, powerPreference: "high-performance"});
    this.renderer.setPixelRatio(Math.min(devicePixelRatio, 1.5));
    this.viewport.append(this.renderer.domElement);
    this.scene = new THREE.Scene();
    this.scene.background = new THREE.Color(0x192738);
    this.camera = new THREE.PerspectiveCamera(40, 1, 0.01, 160);
    this.camera.up.set(0, 0, 1);
    this.orbit = new OrbitControls(this.camera, this.renderer.domElement);
    this.scene.add(new THREE.HemisphereLight(0xf2f5ff, 0x645345, 2.1));
    const key = new THREE.DirectionalLight(0xffffff, 2.5);
    key.position.set(1, -2, 4);
    this.scene.add(key);

    const pitch = 0.29;
    this.columns = Math.ceil(Math.sqrt(run.worlds * 1.45));
    const rows = Math.ceil(run.worlds / this.columns);
    this.pitch = pitch;
    this.width = (this.columns + 1) * pitch;
    this.depth = (rows + 1) * pitch;
    this.rows = rows;
    this.floor = new THREE.Mesh(
      new THREE.PlaneGeometry(this.width, this.depth),
      new THREE.MeshStandardMaterial({color: 0x31516a}),
    );
    this.floor.position.z = -0.012;
    this.scene.add(this.floor);
    this.crowd = new THREE.Group();
    this.parts = rig.parts.map(part => {
      const geometry = new THREE.BufferGeometry();
      geometry.setAttribute("position", new THREE.Float32BufferAttribute(part.vertices.flat(), 3));
      geometry.setIndex(part.faces.flat());
      geometry.computeVertexNormals();
      const color = new THREE.Color().setRGB(...part.color.map(channel => channel / 255), THREE.SRGBColorSpace);
      const mesh = new THREE.InstancedMesh(geometry, new THREE.MeshStandardMaterial({color}), run.worlds);
      mesh.instanceMatrix.setUsage(THREE.DynamicDrawUsage);
      mesh.frustumCulled = false;
      this.crowd.add(mesh);
      return {body: part.body, mesh};
    });
    this.scene.add(this.crowd);
    this.resetCamera();
    new ResizeObserver(() => {
      const {clientWidth: width, clientHeight: height} = this.viewport;
      if (!width || !height) return;
      this.renderer.setSize(width, height, false);
      this.camera.aspect = width / height;
      this.camera.updateProjectionMatrix();
      this.resetCamera();
    }).observe(this.viewport);
  }

  resetCamera() {
    if (controls.mode.value === "overview") {
      const span = Math.max(this.width / Math.max(this.camera.aspect, 0.6), this.depth);
      this.camera.position.set(0, -0.48 * span, 1.7 * span);
      this.orbit.target.set(0, 0, 0.08);
    } else {
      this.camera.position.set(0.44, -0.56, 0.40);
      this.orbit.target.set(0, 0, 0.13);
    }
    this.orbit.update();
  }

  async mode() {
    const detail = controls.mode.value === "detail";
    if (detail && !this.duck) {
      fullMesh ??= new GLTFLoader().loadAsync("/pollen.glb");
      const gltf = await fullMesh;
      this.duck = gltf.scene.clone(true);
      this.bodyNodes = Array.from({length: this.rig.bodyCount}, (_, i) => this.duck.getObjectByName(`body_${i}`));
      if (this.bodyNodes.some(node => !node)) throw new Error("Some Pollen mesh parts have no pose binding");
      this.scene.add(this.duck);
    }
    const showDetail = controls.mode.value === "detail";
    if (this.duck) this.duck.visible = showDetail;
    this.crowd.visible = !showDetail;
    this.resetCamera();
    this.readout();
  }

  getClip(index) {
    if (!this.cache.has(index)) {
      if (this.cache.size >= 8) this.cache.delete(this.cache.keys().next().value);
      const next = fetchData(`/chunk/${this.index}/${index}`)
        .then(response => response.arrayBuffer()).then(buffer => new Float32Array(buffer));
      this.cache.set(index, next);
      next.catch(() => this.cache.delete(index));
    }
    return this.cache.get(index);
  }

  async select(index) {
    const request = Symbol();
    this.request = request;
    this.pending = true;
    const clip = await this.getClip(index);
    if (this.request !== request) return;
    const expected = this.run.entries[index].frames * this.run.worlds * this.rig.bodyCount * 7;
    if (clip.length !== expected) throw new Error("The pose clip does not match its recorded layout");
    this.clip = clip;
    this.current = index;
    this.time = 0;
    this.pending = false;
    this.seek.value = index;
    this.readout();
    if (this.run.entries.length > 1) this.getClip((index + 1) % this.run.entries.length).catch(showError);
  }

  readout() {
    const entry = this.run.entries[this.current];
    if (!entry) return;
    this.element.querySelector(".throughput strong").textContent = entry.rate === null ? "—" : format.format(Math.round(entry.rate));
    this.element.querySelector(".update").textContent = entry.update;
    this.element.querySelector("time").textContent = entry.elapsed;
    this.element.querySelector(".coverage").textContent = controls.mode.value === "detail"
      ? `Full Pollen mesh · world ${controls.world.value}`
      : `${format.format(this.run.worlds)} of ${format.format(this.run.environments)} environments shown`;
  }

  pose(a, b, alpha, x, y) {
    const clip = this.clip;
    pos.set(
      THREE.MathUtils.lerp(clip[a], clip[b], alpha) + x,
      THREE.MathUtils.lerp(clip[a + 1], clip[b + 1], alpha) + y,
      THREE.MathUtils.lerp(clip[a + 2], clip[b + 2], alpha),
    );
    quat.set(clip[a + 4], clip[a + 5], clip[a + 6], clip[a + 3]);
    otherQuat.set(clip[b + 4], clip[b + 5], clip[b + 6], clip[b + 3]);
    quat.slerp(otherQuat, alpha);
  }

  draw(delta) {
    if (!this.clip) return;
    const {run, rig, clip} = this;
    const entry = run.entries[this.current];
    if (playing) this.time += delta;
    const frame = Math.min(this.time / run.sampleSeconds, entry.frames - 1);
    const left = Math.floor(frame), right = Math.min(left + 1, entry.frames - 1);
    const bodyStride = rig.bodyCount * 7;
    const detail = controls.mode.value === "detail" && this.duck;
    const first = detail
      ? THREE.MathUtils.clamp(Math.trunc(Number(controls.world.value) || 0), 0, run.worlds - 1)
      : 0;
    const end = detail ? first + 1 : run.worlds;
    for (let world = first; world < end; world++) {
      const a = (left * run.worlds + world) * bodyStride;
      const b = (right * run.worlds + world) * bodyStride;
      const rootA = a + rig.root * 7, rootB = b + rig.root * 7;
      const jump = Math.hypot(clip[rootB] - clip[rootA], clip[rootB + 1] - clip[rootA + 1], clip[rootB + 2] - clip[rootA + 2]);
      const alpha = jump > 0.18 ? 0 : frame - left;
      const rootX = THREE.MathUtils.lerp(clip[rootA], clip[rootB], alpha);
      const rootY = THREE.MathUtils.lerp(clip[rootA + 1], clip[rootB + 1], alpha);
      const origin = world * bodyStride + rig.root * 7;
      const offsetX = detail ? 0 : (world % this.columns - (this.columns - 1) / 2) * this.pitch
        + THREE.MathUtils.clamp(rootX - clip[origin], -0.04, 0.04);
      const offsetY = detail ? 0 : (Math.floor(world / this.columns) - (this.rows - 1) / 2) * this.pitch
        + THREE.MathUtils.clamp(rootY - clip[origin + 1], -0.04, 0.04);
      const x = offsetX - rootX, y = offsetY - rootY;
      if (detail) {
        this.bodyNodes.forEach((node, i) => {
          this.pose(a + i * 7, b + i * 7, alpha, x, y);
          node.position.copy(pos);
          node.quaternion.copy(quat);
        });
      } else {
        for (const {body, mesh} of this.parts) {
          this.pose(a + body * 7, b + body * 7, alpha, x, y);
          mesh.setMatrixAt(world, transform.compose(pos, quat, scale));
        }
      }
    }
    if (!detail) {
      for (const {mesh} of this.parts) mesh.instanceMatrix.needsUpdate = true;
    }
    this.renderer.render(this.scene, this.camera);
    if (playing && !this.pending && this.time >= entry.frames * run.sampleSeconds) {
      this.select((this.current + 1) % run.entries.length).catch(showError);
    }
  }
}

function showError(error) {
  status.textContent = error.message;
  console.error(error);
}

try {
  const [rig, runs] = await Promise.all(
    ["/rig.json", "/runs.json"].map(path => fetchData(path).then(response => response.json())),
  );
  const replays = runs.map((run, index) => new Replay(run, index, rig));
  controls.world.max = Math.min(...runs.map(run => run.worlds)) - 1;
  async function changeMode() {
    document.querySelector("#world-picker").hidden = controls.mode.value === "overview";
    await Promise.all(replays.map(replay => replay.mode()));
  }
  controls.mode.addEventListener("change", () => changeMode().catch(showError));
  controls.world.addEventListener("change", () => {
    controls.world.value = THREE.MathUtils.clamp(Math.trunc(Number(controls.world.value) || 0), 0, Number(controls.world.max));
    for (const replay of replays) replay.readout();
  });
  controls.play.addEventListener("click", () => {
    playing = !playing;
    controls.play.textContent = playing ? "Pause" : "Play";
    controls.play.setAttribute("aria-pressed", playing);
  });
  document.querySelector("#reset").addEventListener("click", () => {
    for (const replay of replays) replay.resetCamera();
  });
  await Promise.all([...replays.map(replay => replay.select(0)), changeMode()]);
  status.textContent = "";
  let last = performance.now();
  function animate(now) {
    const delta = (now - last) / 1000;
    const cadence = controls.mode.value === "detail" ? 1 / 60 : 1 / 30;
    if (delta >= cadence - 0.001) {
      for (const replay of replays) replay.draw(Math.min(delta, 0.12));
      last = now;
    }
    requestAnimationFrame(animate);
  }
  requestAnimationFrame(animate);
} catch (error) {
  showError(error);
}
