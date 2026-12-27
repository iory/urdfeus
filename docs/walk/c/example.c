/* cc -O3 example.c walk_policy.c -lm -o example && ./example policy.bin
 *
 * Shows the calls. The sensor values here are constants of a robot that stands still: replace them
 * with your IMU and servo readings, and send the targets to the servos. */
#include <stdio.h>
#include <time.h>
#include "walk_policy.h"

static uint16_t weights[WALK_WEIGHTS];
static walk_t walk;

int main(int argc, char **argv) {
    static const char *const names[WALK_JOINTS] = WALK_JOINT_NAMES;
    const float up[3] = {0, 0, 1}, gyro[3] = {0, 0, 0}, dq[WALK_JOINTS] = {0};
    const float q[WALK_JOINTS] = WALK_HOME, forward[3] = {1, 0, 0};
    float target[WALK_JOINTS];
    const int steps = 100;
    FILE *file = argc == 2 ? fopen(argv[1], "rb") : NULL;
    size_t bytes;
    clock_t start;
    int i;

    if (!file) {
        fprintf(stderr, "usage: example policy.bin\n");
        return 1;
    }
    bytes = fread(weights, 1, sizeof weights, file);
    fclose(file);
    if (walk_init(&walk, weights, bytes)) {
        fprintf(stderr, "policy.bin does not belong to %s\n", WALK_ROBOT);
        return 1;
    }
    start = clock();
    for (i = 0; i < steps; i++) walk_step(&walk, up, gyro, q, dq, forward, target);
    printf("%s: %.2f ms per step, one step is due every %.1f ms\n", WALK_ROBOT,
           1e3 * (double)(clock() - start) / CLOCKS_PER_SEC / steps, 1e3 * (double)WALK_PERIOD);
    for (i = 0; i < WALK_JOINTS; i++) printf("%-28s %+.4f rad\n", names[i], (double)target[i]);
    return 0;
}
