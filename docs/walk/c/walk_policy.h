/* Walking policy for one robot: sensor values in, joint angle targets out. C99, no dependencies.
 *
 * Everything about the robot is in walk_robot.h, the network weights are in policy.bin.
 * Units are SI (rad, rad/s). Joints are in the order of WALK_JOINT_NAMES, with the zero and the
 * direction of the robot's URDF. The body frame is x forward, y left, z up.
 */
#ifndef WALK_POLICY_H
#define WALK_POLICY_H

#include <stddef.h>
#include <stdint.h>
#include "walk_robot.h"

#ifdef __cplusplus
extern "C" {
#endif

#define WALK_SLOTS 12
#define WALK_FRAME (6 + 3 * WALK_SLOTS)
#define WALK_HISTORY 3

typedef struct {
    const uint16_t *weights;                 /* contents of policy.bin; may stay in flash */
    float frames[WALK_HISTORY][WALK_FRAME];  /* newest first */
    float action[WALK_SLOTS];
    float asked[3];
    float clock;
    int started;
    float work[2][WALK_WIDEST];
} walk_t;

/* weights: the contents of policy.bin (little-endian 16-bit floats, aligned to 2 bytes), kept by
 * reference. bytes: its size. Returns 0, or -1 if the size does not belong to this robot. */
int walk_init(walk_t *w, const uint16_t *weights, size_t bytes);

/* Forget the past. Call before walking starts again, with the robot in WALK_HOME. */
void walk_reset(walk_t *w);

/* One control step. Call every WALK_PERIOD seconds and hold the targets in between.
 *   up       world up as a unit vector in the body frame; (0, 0, 1) when upright. For an IMU at rest
 *            this is the direction of the measured acceleration.
 *   gyro     angular velocity in the body frame
 *   q, dq    joint angles and velocities
 *   command  forward, left, turn left; each -1..1 as a share of WALK_MAX_SPEED. Ramped inside.
 *   target   joint angle targets for the servos (gains WALK_KP, WALK_KD) */
void walk_step(walk_t *w, const float up[3], const float gyro[3], const float q[WALK_JOINTS],
               const float dq[WALK_JOINTS], const float command[3], float target[WALK_JOINTS]);

#ifdef __cplusplus
}
#endif
#endif
