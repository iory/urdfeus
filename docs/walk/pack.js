// The files that let a C program walk one robot.
export const SOURCES = ['walk_policy.h', 'walk_policy.c', 'example.c'];

function number(v) {
  const s = String(Math.fround(v) === 0 ? 0 : +v.toPrecision(9));
  return `${/[.e]/.test(s) ? s : `${s}.0`}f`;
}
const list = values => `{${values.map(number).join(', ')}}`;

function header(robot, layers) {
  const fit = robot.adapt ?? {offset: Array(12).fill(0), scale: Array(12).fill(1), command: [1, 1, 1]};
  const slots = values => list(robot.active.map(k => values[k]));
  const speed = robot.length / robot.time, [forward, left, turn] = robot.command_scale;
  const held = Object.entries(robot.held ?? {});
  return `/* ${robot.name}: constants of the walking policy. Generated; belongs to the policy.bin beside it. */
#ifndef WALK_ROBOT_H
#define WALK_ROBOT_H

#define WALK_ROBOT ${JSON.stringify(robot.name)}
#define WALK_JOINTS ${robot.active.length}
#define WALK_JOINT_NAMES {${robot.joints.map(j => JSON.stringify(j)).join(', ')}}

/* Seconds between two calls of walk_step. */
#define WALK_PERIOD ${number(robot.control_dt)}
/* Speed at command 1: forward [m/s], left [m/s], turn left [rad/s]. Zero: the legs cannot do it. */
#define WALK_MAX_SPEED ${list([forward * speed, left * speed, turn / robot.time])}

/* Standing pose [rad]. */
#define WALK_HOME ${list(robot.home)}
/* Servos of the simulation: torque = KP (target - q) - KD dq [N m/rad, N m s/rad], at most EFFORT
 * [N m] at rest, falling linearly to zero at NO_LOAD_SPEED [rad/s].${robot.assumed.includes('motor strength') ? ' ASSUMED: not in the robot model.' : ''} */
#define WALK_KP ${list(robot.kp)}
#define WALK_KD ${list(robot.kd)}
#define WALK_EFFORT ${list(robot.effort)}
#define WALK_NO_LOAD_SPEED ${list(robot.velocity)}
${held.length ? `/* Other joints that are not at zero: ${held.map(([j, a]) => `${j} = ${a} rad`).join(', ')}. All others are held at zero. */\n` : '/* All other joints are held at zero. */\n'}${robot.root_rpy ? `/* The root link of the URDF is not x forward, z up: turn it by roll, pitch, yaw = ${robot.root_rpy.map(a => a.toFixed(4)).join(', ')} to get the body frame. */\n` : ''}
/* Used by walk_policy.c. */
#define WALK_TIME ${number(robot.time)}
#define WALK_LAYERS {${layers.map(l => `{${l.join(', ')}}`).join(', ')}}
#define WALK_WEIGHTS ${layers.reduce((n, [r, c]) => n + r * (c + 1), 0)}
#define WALK_WIDEST ${Math.max(...layers.flat())}
#define WALK_SLOT {${robot.active.join(', ')}}
#define WALK_SIGN ${list(robot.signs)}
#define WALK_OFFSET ${slots(robot.offset)}
#define WALK_SCALE ${slots(robot.scale)}
#define WALK_LOW ${slots(robot.low)}
#define WALK_HIGH ${slots(robot.high)}
#define WALK_DESCRIPTOR ${list(robot.tail)}
#define WALK_ACTION_OFFSET ${list(fit.offset)}
#define WALK_ACTION_SCALE ${list(fit.scale)}
#define WALK_COMMAND_SCALE ${list(fit.command)}

#endif
`;
}

function readme(robot, verdict) {
  return `Walking policy of ${robot.name} for C

  cc -O3 example.c walk_policy.c -lm -o example && ./example policy.bin

walk_policy.h   the three functions to call, with units and axes
walk_policy.c   the network and the conversion of sensor values and joint angles
walk_robot.h    joint names, standing pose, servo gains, speeds of this robot
policy.bin      network weights, little-endian 16-bit floats
example.c       how to call it

Needs an IMU (tilt and angular velocity) and the angle and velocity of every leg joint.
The weights can stay in flash; walk_t takes about ${Math.ceil(robot.stateBytes / 1024)} KiB of RAM.

${verdict.passed ? 'Walks in simulation' : `Does NOT walk well enough even in simulation (${verdict.reason})`}, on a flat floor.
Never tried on the real robot: hang it up or hold it at first, limit the torque, and add your own
stop for when it tips over.
${robot.assumed.length ? `Not in the robot model and assumed here: ${robot.assumed.join(' and ')}.\n` : ''}`;
}

// robot: data/<name>.json; layers: shapes from robots.json; verdict: its entry in robots.json
export function textFiles(robot, layers, verdict) {
  const widest = Math.max(...layers.flat()), stateBytes = 4 * (3 * 42 + 12 + 3 + 2 + 2 * widest) + 8;
  return {'walk_robot.h': header(robot, layers), 'README.txt': readme({...robot, stateBytes}, verdict)};
}
