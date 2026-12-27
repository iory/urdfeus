import * as THREE from 'three';
import {OrbitControls} from 'three/addons/controls/OrbitControls.js';
import {GLTFLoader} from 'three/addons/loaders/GLTFLoader.js';
import {DRACOLoader} from 'three/addons/loaders/DRACOLoader.js';
import URDFLoader from 'urdf-loader';
import {zipSync, strToU8} from 'three/addons/libs/fflate.module.js';
import {Policy, Walker} from './core.js';
import {SOURCES, textFiles} from './pack.js';

const MUJOCO = 'https://cdn.jsdelivr.net/npm/@mujoco/mujoco@3.11.0/mujoco.js';
const MODELS = '../models', MAX_CATCH_UP = 0.1, PUSH_SHARE = 0.25, FALLEN_SECONDS = 1.5;
const KINDS = {quadruped: 'Four legs', biped: 'Two legs'};
const $ = id => document.getElementById(id);
const wait = message => { $('wait').textContent = message; };

async function json(url) {
  const r = await fetch(url);
  if (!r.ok) throw new Error(`${url}: HTTP ${r.status}`);
  return r.json();
}

// ---------- scene ----------
const renderer = new THREE.WebGLRenderer({canvas: $('view'), antialias: true});
renderer.setPixelRatio(Math.min(devicePixelRatio, 2));
renderer.shadowMap.enabled = true;
const scene = new THREE.Scene();
scene.background = new THREE.Color(0x1a1e26);
const camera = new THREE.PerspectiveCamera(40, 1, 0.01, 200);
camera.up.set(0, 0, 1);
const controls = new OrbitControls(camera, renderer.domElement);
controls.enableDamping = true;
controls.enablePan = false;
controls.maxPolarAngle = Math.PI / 2 - 0.03; // stay above the floor
scene.add(new THREE.HemisphereLight(0xffffff, 0x556070, 1.6));
const sun = new THREE.DirectionalLight(0xffffff, 2.2);
sun.castShadow = true;
const FINGERS = matchMedia('(pointer:coarse)').matches;
sun.shadow.mapSize.setScalar(FINGERS ? 1024 : 2048);
scene.add(sun, sun.target);
// A checkered floor that follows the robot in whole tiles, so that it never ends.
const tile = (() => {
  const c = document.createElement('canvas');
  c.width = c.height = 2;
  const g = c.getContext('2d');
  g.fillStyle = '#3a424f'; g.fillRect(0, 0, 2, 2);
  g.fillStyle = '#434c5b'; g.fillRect(0, 0, 1, 1); g.fillRect(1, 1, 1, 1);
  const t = new THREE.CanvasTexture(c);
  t.wrapS = t.wrapT = THREE.RepeatWrapping;
  t.magFilter = THREE.NearestFilter;
  t.colorSpace = THREE.SRGBColorSpace;
  t.repeat.set(100, 100);
  return t;
})();
const floor = new THREE.Mesh(new THREE.PlaneGeometry(200, 200), new THREE.MeshLambertMaterial({map: tile}));
floor.receiveShadow = true;
scene.add(floor);
const draco = new DRACOLoader();
draco.setDecoderPath('https://cdn.jsdelivr.net/npm/three@0.160.0/examples/jsm/libs/draco/');

function loadLooks(entry) {
  return new Promise((resolve, reject) => {
    const manager = new THREE.LoadingManager(), loader = new URDFLoader(manager), failed = [];
    let robot = null;
    loader.packages = pkg => `${MODELS}/${pkg}`;
    loader.loadMeshCb = (path, m, done) => {
      const gltf = new GLTFLoader(m);
      gltf.setDRACOLoader(draco);
      gltf.load(path, g => {
        g.scene.traverse(o => {
          if (o.isMesh) { o.castShadow = true; o.material.metalness = 0; o.material.roughness = 0.85; }
        });
        done(g.scene);
      }, undefined, e => { failed.push(path); done(null, e); });
    };
    manager.onLoad = () => failed.length ? reject(new Error(`Could not load ${failed[0]}`)) : resolve(robot);
    loader.load(`${MODELS}/${entry.name}/${entry.urdf}`, r => { robot = r; }, undefined, reject);
  });
}

// ---------- one robot ----------
let mujoco, index, manifest, current = null, asked = 0, fallenFor = 0, behind = 0;
const policies = {}, base = new THREE.Matrix4(), turn = new THREE.Matrix4(), shift = new THREE.Vector3(), quat = new THREE.Quaternion();

async function policyOf(name) {
  if (!policies[name]) {
    const {file, layers} = index.policies[name], r = await fetch(`data/${file}`);
    if (!r.ok) throw new Error(`${file}: HTTP ${r.status}`);
    policies[name] = new Policy(await r.arrayBuffer(), layers);
  }
  return policies[name];
}

async function bytes(url) {
  const r = await fetch(url);
  if (!r.ok) throw new Error(`${url}: HTTP ${r.status}`);
  return new Uint8Array(await r.arrayBuffer());
}

// Everything a C program needs to walk the robot on screen, as one zip file.
async function save() {
  const {robot} = current, {name} = robot, {file, layers} = index.policies[robot.policy];
  const [weights, ...sources] = await Promise.all([bytes(`data/${file}`), ...SOURCES.map(s => bytes(`c/${s}`))]);
  const files = {'policy.bin': weights};
  SOURCES.forEach((s, i) => { files[s] = sources[i]; });
  Object.entries(textFiles(robot, layers, index.robots[name])).forEach(([path, content]) => { files[path] = strToU8(content); });
  const url = URL.createObjectURL(new Blob([zipSync({[`${name}_walk`]: files})], {type: 'application/zip'}));
  const a = document.createElement('a');
  a.href = url; a.download = `${name}_walk.zip`; a.click();
  setTimeout(() => URL.revokeObjectURL(url), 60000); // iPhones ask before they save
}

// A robot must also fit into the width of an upright phone.
const distance = () => Math.max(1, 0.65 / camera.aspect);

async function show(name) {
  const ticket = ++asked;
  wait(`Loading ${name}`);
  document.querySelectorAll('.item').forEach(b => b.classList.toggle('on', b.dataset.name === name));
  history.replaceState(null, '', `?m=${encodeURIComponent(name)}`);
  const [robot, looks] = await Promise.all([json(`data/${name}.json`), loadLooks(manifest[name])]);
  const policy = await policyOf(robot.policy);
  if (ticket !== asked) return;
  if (current) {
    scene.remove(current.group);
    current.group.traverse(o => { o.geometry?.dispose(); });
    current.walker.dispose();
  }
  const group = new THREE.Group();
  group.matrixAutoUpdate = false;
  group.add(looks);
  if (robot.root_rpy) looks.setRotationFromEuler(new THREE.Euler(...robot.root_rpy, 'ZYX'));
  Object.entries(robot.held ?? {}).forEach(([j, angle]) => looks.joints[j].setJointValue(angle));
  const joints = robot.joints.map(j => {
    if (!looks.joints[j]) throw new Error(`${name}: joint ${j} is missing from the gallery model`);
    looks.joints[j].ignoreLimits = true;
    return looks.joints[j];
  });
  scene.add(group);
  current = {robot, looks, joints, group, walker: new Walker(mujoco, robot, policy)};
  window.demo = current;
  behind = 0; fallenFor = 0;
  pose();
  const box = new THREE.Box3().setFromObject(group), size = Math.max(...box.getSize(new THREE.Vector3()).toArray());
  current.look = 0.5 * box.max.z;
  controls.target.set(...current.walker.data.qpos.slice(0, 2), current.look);
  camera.position.copy(controls.target).add(new THREE.Vector3(1.5, -1.9, 0.75).multiplyScalar(size * distance()));
  controls.minDistance = 0.8 * size; controls.maxDistance = 12 * size;
  camera.near = size / 50; camera.far = size * 60; camera.updateProjectionMatrix();
  scene.fog = new THREE.Fog(0x1a1e26, size * 8, size * 28);
  const reach = size * 1.5;
  Object.assign(sun.shadow.camera, {left: -reach, right: reach, top: reach, bottom: -reach, near: 0.1 * size, far: 12 * size});
  sun.shadow.camera.updateProjectionMatrix();
  current.size = size;
  // Two tiles per hip height, rounded to a size whose multiples are easy to read.
  current.tile = [0.05, 0.1, 0.2, 0.5].find(t => t >= 0.4 * robot.length) ?? 1;
  tile.repeat.set(100 / current.tile, 100 / current.tile);
  describe(name);
  wait('');
}

function describe(name) {
  const {robot} = current, meta = index.robots[name];
  $('name').textContent = name;
  $('pick').textContent = name.replace(/_robot$/, '');
  $('pick').classList.toggle('no', !meta.passed);
  $('stick').classList.toggle('straight', robot.command_scale[2] === 0);
  $('slide').classList.toggle('off', robot.command_scale[1] === 0);
  $('facts').textContent = `${robot.joints.length} leg joints, ${meta.mass} kg, hips ${(robot.length * 100).toFixed(0)} cm high. `
    + (robot.legs === 4 && robot.held ? 'The middle legs are held up; it walks on the other four.' : 'Arms and head are fixed.')
    + (robot.assumed.length ? ` Assumed, not in the model: ${robot.assumed.join(' and ')}.` : '');
  $('verdict').textContent = meta.passed ? '' : `Does not walk well enough yet: ${meta.reason}.`;
  $('verdict').className = 'no';
  [0, 1, 2].forEach(k => {
    const off = robot.command_scale[k] === 0;
    $(`c${k}`).disabled = off;
    $(`c${k}`).parentElement.classList.toggle('off', off);
    $(`c${k}`).parentElement.title = off ? 'The legs have no joint for this' : '';
  });
  numbers();
}

function numbers() {
  if (!current) return;
  const {robot: r} = current, speed = r.length / r.time;
  [0, 1].forEach(k => { $(`o${k}`).textContent = r.command_scale[k] ? `${($(`c${k}`).value * r.command_scale[k] * speed).toFixed(2)} m/s` : 'none'; });
  $('o2').textContent = r.command_scale[2] ? `${($('c2').value * r.command_scale[2] / r.time * 180 / Math.PI).toFixed(0)}°/s` : 'none';
  const moves = [0, 1].filter(k => +$(`c${k}`).value).map(k => $(`o${k}`).textContent);
  if (+$('c2').value) moves.push($('o2').textContent);
  $('speed').textContent = moves.join('  ') || 'standing';
  PADS.forEach(p => p.draw());
}

function pose() {
  const {walker: {data}, robot, joints, group} = current, q = data.qpos;
  quat.set(q[4], q[5], q[6], q[3]);
  base.makeRotationFromQuaternion(quat).setPosition(q[0], q[1], q[2]);
  // The physics puts the base at the middle of the hips; the model has it at its root link.
  shift.fromArray(robot.origin_in_base).negate();
  group.matrix.multiplyMatrices(base, turn.makeTranslation(shift));
  joints.forEach((j, i) => j.setJointValue(robot.home[i] + robot.signs[i] * q[7 + i]));
}

// ---------- commands ----------
const held = new Set();
const KEYS = {KeyW: [0, 1], KeyS: [0, -1], KeyQ: [1, 1], KeyE: [1, -1], KeyA: [2, 1], KeyD: [2, -1]};
const typing = e => e.target.matches?.('input[type=search]');
addEventListener('keydown', e => {
  if (typing(e)) return;
  if (KEYS[e.code]) held.add(e.code);
  else if (e.code === 'Space' && !e.repeat) { e.preventDefault(); push(); }
});
addEventListener('keyup', e => held.delete(e.code));
addEventListener('blur', () => held.clear());
function command() {
  if (!held.size) return [0, 1, 2].map(k => +$(`c${k}`).value);
  const c = [0, 0, 0];
  held.forEach(code => { const [k, s] = KEYS[code]; c[k] += s; });
  return c;
}
// Thumb pads move the sliders, which hold the command; letting go stops the robot.
const DEAD = 0.15;
function pad(id, xAxis, yAxis) {
  const el = $(id), knob = el.querySelector('b'), able = k => k !== null && !$(`c${k}`).disabled;
  const travel = () => [(el.clientWidth - knob.offsetWidth) / 2, (el.clientHeight - knob.offsetHeight) / 2];
  const set = (k, v) => {
    if (k !== null) $(`c${k}`).value = able(k) && Math.abs(v) > DEAD ? Math.sign(v) * (Math.abs(v) - DEAD) / (1 - DEAD) : 0;
  };
  let finger = null;
  const move = e => {
    const r = el.getBoundingClientRect(), [reach] = travel();
    let x = able(xAxis) ? (e.clientX - r.left - r.width / 2) / reach : 0, y = able(yAxis) ? (r.top + r.height / 2 - e.clientY) / reach : 0;
    const far = Math.max(1, Math.hypot(x, y));
    x /= far; y /= far;
    // Left is positive, as in the robot's own frame.
    set(xAxis, -x); set(yAxis, y);
    numbers();
    knob.style.transform = `translate(${x * reach}px,${-y * reach}px)`;
  };
  const end = e => {
    if (e.pointerId !== finger) return;
    finger = null;
    el.classList.remove('held');
    set(xAxis, 0); set(yAxis, 0);
    numbers();
  };
  el.addEventListener('pointerdown', e => {
    if (finger !== null) return;
    e.preventDefault();
    finger = e.pointerId;
    el.setPointerCapture(finger);
    el.classList.add('held');
    move(e);
  });
  el.addEventListener('pointermove', e => { if (e.pointerId === finger) move(e); });
  ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(t => el.addEventListener(t, end));
  const draw = () => {
    if (finger !== null) return;
    const at = k => k === null ? 0 : +$(`c${k}`).value, [reach] = travel();
    knob.style.transform = `translate(${-at(xAxis) * reach}px,${-at(yAxis) * reach}px)`;
  };
  return {draw};
}
const PADS = [pad('stick', 2, 0), pad('slide', 1, null)];

[0, 1, 2].forEach(k => $(`c${k}`).addEventListener('input', numbers));
$('stop').onclick = () => { [0, 1, 2].forEach(k => { $(`c${k}`).value = 0; }); numbers(); };
['again', 'again2'].forEach(id => { $(id).onclick = () => current?.walker.reset(Math.random); });
['push', 'push2'].forEach(id => { $(id).onclick = push; });
document.querySelectorAll('.save').forEach(b => { b.onclick = () => { if (current) save().catch(fail); }; });

// ---------- small screens ----------
function drawer(open) {
  $('side').classList.toggle('open', open);
  if (open) document.querySelector('.item.on')?.scrollIntoView({block: 'center'});
}
function about(open) {
  $('info').classList.toggle('open', open);
  $('about').setAttribute('aria-expanded', String(open));
}
function neighbour(by) {
  const names = order(''), at = names.indexOf(document.querySelector('.item.on')?.dataset.name ?? current?.robot.name);
  show(names[(at + by + names.length) % names.length]).catch(fail);
}
$('pick').onclick = () => { about(false); drawer(true); };
$('close').onclick = () => drawer(false);
$('about').onclick = () => about(!$('info').classList.contains('open'));
$('prev').onclick = () => neighbour(-1);
$('next').onclick = () => neighbour(1);
$('view').addEventListener('pointerdown', () => about(false));
addEventListener('keydown', e => { if (e.key === 'Escape') { drawer(false); about(false); } });
function push() {
  if (!current) return;
  const {walker: {data}, robot: r} = current, a = 2 * Math.PI * Math.random(), v = PUSH_SHARE * r.length / r.time;
  data.qvel[0] += v * Math.cos(a);
  data.qvel[1] += v * Math.sin(a);
}

// ---------- loop ----------
let last = performance.now();
function frame(now) {
  requestAnimationFrame(frame);
  const {clientWidth: w, clientHeight: h} = $('stage'), seconds = Math.min((now - last) / 1000, MAX_CATCH_UP);
  last = now;
  const ratio = renderer.getPixelRatio();
  if ($('view').width !== Math.floor(w * ratio) || $('view').height !== Math.floor(h * ratio)) {
    const before = distance();
    renderer.setSize(w, h, false);
    camera.aspect = w / h;
    // Turning the phone keeps the robot in view.
    camera.position.sub(controls.target).multiplyScalar(distance() / before).add(controls.target);
    // Centre the robot between the bar and the pads of an upright phone.
    const covered = h > w ? $('pads').offsetHeight - $('bar').offsetHeight : 0;
    if (covered > 0) camera.setViewOffset(w, h, 0, covered / 2, w, h); else camera.clearViewOffset();
    PADS.forEach(p => p.draw());
    camera.updateProjectionMatrix();
  }
  if (current) {
    const {walker, robot} = current;
    behind += seconds;
    while (behind >= robot.control_dt) { walker.step(command()); behind -= robot.control_dt; }
    fallenFor = walker.fallen() ? fallenFor + seconds : 0;
    if (fallenFor > FALLEN_SECONDS) { walker.reset(Math.random); fallenFor = 0; }
    pose();
    const [x, y] = walker.data.qpos, target = new THREE.Vector3(x, y, current.look);
    const move = target.sub(controls.target).multiplyScalar(fallenFor || controls.target.distanceTo(target) > 4 * current.size ? 1 : Math.min(1, 6 * seconds));
    controls.target.add(move); camera.position.add(move);
    const step = 2 * current.tile;
    floor.position.set(Math.round(x / step) * step, Math.round(y / step) * step, 0);
    sun.target.position.set(x, y, 0);
    sun.position.set(x + 1.2 * current.size, y - 1.6 * current.size, 3.5 * current.size);
  }
  controls.update();
  renderer.render(scene, camera);
}

// ---------- list ----------
function order(query, kind = null) {
  const kinds = Object.keys(KINDS), rank = n => kinds.indexOf(index.robots[n].kind);
  return Object.keys(index.robots).filter(n => (!kind || index.robots[n].kind === kind) && n.toLowerCase().includes(query))
    .sort((a, b) => rank(a) - rank(b) || index.robots[b].passed - index.robots[a].passed || a.localeCompare(b));
}

function list() {
  const query = $('q').value.trim().toLowerCase(), box = $('list');
  box.replaceChildren();
  for (const [kind, title] of Object.entries(KINDS)) {
    const names = order(query, kind);
    if (!names.length) continue;
    const head = document.createElement('h2');
    head.textContent = `${title} (${names.length})`;
    box.append(head);
    for (const name of names) {
      const b = document.createElement('button'), img = document.createElement('img'), label = document.createElement('span'), state = document.createElement('i');
      b.className = 'item'; b.dataset.name = name; b.title = name;
      b.classList.toggle('on', current?.robot.name === name);
      img.src = `../thumbnails/${name}.webp`; img.alt = ''; img.loading = 'lazy';
      label.textContent = name.replace(/_robot$/, '');
      state.textContent = index.robots[name].passed ? 'walks' : 'not yet';
      state.classList.toggle('no', !index.robots[name].passed);
      b.append(img, label, state);
      b.onclick = () => { drawer(false); show(name).catch(fail); };
      box.append(b);
    }
  }
  if (!box.children.length) box.textContent = 'No robot matches.';
}
$('q').addEventListener('input', list);

function fail(error) { console.error(error); wait(`Something went wrong: ${error.message}`); }

(async () => {
  const [module, robots, models] = await Promise.all([import(MUJOCO), json('data/robots.json'), json('../manifest.json')]);
  index = robots;
  manifest = Object.fromEntries(models.map(e => [e.name, e]));
  mujoco = await module.default();
  list();
  const asked = new URLSearchParams(location.search).get('m');
  const first = index.robots[asked] ? asked : Object.keys(index.robots).find(n => index.robots[n].passed);
  requestAnimationFrame(frame);
  await show(first);
})().catch(fail);
