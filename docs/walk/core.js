// Policy and servo loop of the walking demo, shared by the page and the Node check.
// What the network expects, fixed by its training:
// dimensionless proprioception (3 frames, newest first), command, gait clock, robot constants.

const GAIT_PERIOD = 3.3; // in sqrt(length / g)
// Time in which a command may go from zero to its limit, in sqrt(length / g). Some robots fall when the
// command jumps.
const COMMAND_RAMP = 6;
const HISTORY = 3, FRAME = 42, JOINTS = 12;

function halfToFloat(h) {
  const s = h & 0x8000 ? -1 : 1, e = (h >> 10) & 31, f = h & 1023;
  if (e === 0) return s * f * 2 ** -24;
  if (e === 31) return f ? NaN : s * Infinity;
  return s * (1 + f / 1024) * 2 ** (e - 15);
}

export class Policy {
  constructor(buffer, layers) {
    const half = new Uint16Array(buffer);
    const need = layers.reduce((n, [r, c]) => n + r * c + r, 0);
    if (half.length !== need) throw new Error(`policy file has ${half.length} numbers, expected ${need}`);
    let at = 0;
    const take = n => Float32Array.from(half.subarray(at, at += n), halfToFloat);
    this.layers = layers.map(([rows, cols]) => ({rows, cols, w: take(rows * cols), b: take(rows)}));
    this.inputs = layers[0][1];
  }

  run(input) {
    let x = input;
    this.layers.forEach(({rows, cols, w, b}, i) => {
      const y = new Float32Array(rows), last = i === this.layers.length - 1;
      for (let r = 0; r < rows; r++) {
        let sum = b[r];
        for (let c = 0, k = r * cols; c < cols; c++) sum += w[k + c] * x[c];
        y[r] = last || sum > 0 ? sum : Math.expm1(sum);
      }
      x = y;
    });
    return x;
  }
}

export class Walker {
  // mujoco: loaded @mujoco/mujoco module; robot: data/<name>.json; policy: Policy
  constructor(mujoco, robot, policy) {
    this.mujoco = mujoco; this.robot = robot; this.policy = policy;
    this.model = mujoco.MjModel.from_xml_string(robot.mjcf);
    this.data = new mujoco.MjData(this.model);
    this.input = new Float32Array(HISTORY * FRAME + 6 + robot.tail.length);
    if (this.input.length < policy.inputs) throw new Error(`policy wants ${policy.inputs} inputs, robot gives ${this.input.length}`);
    this.input.set(robot.tail, HISTORY * FRAME + 6);
    this.reset();
  }

  dispose() { this.data.delete(); this.model.delete(); }

  reset(random = () => 0.5) {
    const {mujoco, model, data} = this;
    mujoco.mj_resetData(model, data);
    data.qpos[2] = this.robot.height + 0.002;
    for (let i = 0; i < this.robot.active.length; i++) data.qpos[7 + i] = 0.04 * (random() - 0.5);
    mujoco.mj_forward(model, data);
    this.clock = GAIT_PERIOD * (random() - 0.5) + GAIT_PERIOD / 2;
    this.action = new Float32Array(JOINTS);
    this.frames = null;
    this.asked = [0, 0, 0];
  }

  // Third row of the base rotation: world up in the base frame.
  up() {
    const [w, x, y, z] = this.data.qpos.slice(3, 7);
    return [2 * (x * z - w * y), 2 * (y * z + w * x), 1 - 2 * (x * x + y * y)];
  }

  heading() {
    const [w, x, y, z] = this.data.qpos.slice(3, 7);
    return Math.atan2(2 * (w * z + x * y), 1 - 2 * (y * y + z * z));
  }

  fallen() {
    const biped = this.robot.legs === 2;
    return this.up()[2] < (biped ? Math.SQRT1_2 : 0.5) || this.data.qpos[2] < (biped ? 0.65 : 0.5) * this.robot.length;
  }

  // One control step. command: [forward, left, turn left] as shares (-1..1) of the robot's limits.
  step(command) {
    const {mujoco, model, data, robot: r} = this;
    const up = this.up(), frame = new Float32Array(FRAME);
    for (let k = 0; k < 3; k++) { frame[k] = -up[k]; frame[3 + k] = data.qvel[3 + k] * r.time; }
    r.active.forEach((slot, i) => {
      frame[6 + slot] = (data.qpos[7 + i] - r.offset[slot]) * 1.5;
      frame[18 + slot] = data.qvel[6 + i] * r.time * 0.4;
      frame[30 + slot] = this.action[slot] * 0.5;
    });
    this.frames = this.frames ? [frame, ...this.frames.slice(0, HISTORY - 1)] : Array(HISTORY).fill(frame);
    this.frames.forEach((f, k) => this.input.set(f, k * FRAME));
    const most = r.control_dt / r.time / COMMAND_RAMP;
    this.asked = command.map((c, k) => {
      const wanted = r.command_scale[k] > 0 ? Math.max(-1, Math.min(1, c)) : 0;
      return this.asked[k] + Math.max(-most, Math.min(most, wanted - this.asked[k]));
    });
    const asked = this.asked;
    const moving = asked.some(c => Math.abs(c) > 1e-3) ? 1 : 0;
    const angle = 2 * Math.PI * ((this.clock / GAIT_PERIOD) % 1);
    // Numbers found for this robot after training; the network itself is shared.
    const fit = r.adapt;
    const told = fit ? asked.map((c, k) => c * fit.command[k]) : asked;
    this.input.set([...told, Math.sin(angle) * moving, Math.cos(angle) * moving, moving], HISTORY * FRAME);
    this.action = this.policy.run(this.input).map((a, k) => Math.max(-6, Math.min(6, fit ? a * fit.scale[k] + fit.offset[k] : a)));
    r.active.forEach((slot, i) => {
      data.ctrl[i] = Math.max(r.low[slot], Math.min(r.high[slot], r.offset[slot] + r.scale[slot] * this.action[slot]));
    });
    for (let s = 0; s < r.substeps; s++) {
      if (s % r.limit_every === 0) {
        // Torque falls linearly from stall to no-load speed.
        const range = model.actuator_forcerange;
        for (let i = 0; i < r.active.length; i++) {
          const ratio = data.qvel[6 + i] / r.velocity[i];
          range[2 * i] = -r.effort[i] * Math.max(0, Math.min(1, 1 + ratio));
          range[2 * i + 1] = r.effort[i] * Math.max(0, Math.min(1, 1 - ratio));
        }
      }
      mujoco.mj_step(model, data);
    }
    this.clock += r.control_dt / r.time;
  }
}
