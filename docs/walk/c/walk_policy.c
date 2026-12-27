#include "walk_policy.h"

#include <math.h>
#include <string.h>

#define GAIT_PERIOD 3.3f   /* in units of WALK_TIME */
#define COMMAND_RAMP 6.0f  /* time from zero to a full command, in units of WALK_TIME */
#define ACTION_LIMIT 6.0f
#define LANES 16
#define TWO_PI 6.28318530717958648f
#define LAYERS (sizeof SHAPE / sizeof SHAPE[0])

static const int SHAPE[][2] = WALK_LAYERS; /* rows, columns */
static const int SLOT[WALK_JOINTS] = WALK_SLOT;
static const float SIGN[WALK_JOINTS] = WALK_SIGN;
static const float HOME[WALK_JOINTS] = WALK_HOME;
static const float OFFSET[WALK_JOINTS] = WALK_OFFSET;
static const float SCALE[WALK_JOINTS] = WALK_SCALE;
static const float LOW[WALK_JOINTS] = WALK_LOW;
static const float HIGH[WALK_JOINTS] = WALK_HIGH;
static const float CAN[3] = WALK_MAX_SPEED;
static const float ROBOT[] = WALK_DESCRIPTOR;
static const float ACTION_OFFSET[WALK_SLOTS] = WALK_ACTION_OFFSET;
static const float ACTION_SCALE[WALK_SLOTS] = WALK_ACTION_SCALE;
static const float COMMAND_SCALE[3] = WALK_COMMAND_SCALE;

static float clamp(float x, float low, float high) { return x < low ? low : x > high ? high : x; }

/* 16-bit float to 32-bit float; exact for every finite value. */
static float widen(uint16_t half) {
    union { uint32_t bits; float value; } wide;
    wide.bits = (uint32_t)(half & 0x7fffu) << 13 | (uint32_t)(half & 0x8000u) << 16;
    return wide.value * 5.192296858534828e33f; /* 2^112: difference of the exponent offsets */
}

/* Sum of weight[i] * x[i]. Independent partial sums let the compiler use vector instructions. */
static float dot(const uint16_t *weight, const float *x, int n) {
    float part[LANES] = {0}, sum = 0.0f;
    int i = 0, k;
    for (; i + LANES <= n; i += LANES)
        for (k = 0; k < LANES; k++) part[k] += widen(weight[i + k]) * x[i + k];
    for (; i < n; i++) sum += widen(weight[i]) * x[i];
    for (k = 0; k < LANES; k++) sum += part[k];
    return sum;
}

int walk_init(walk_t *w, const uint16_t *weights, size_t bytes) {
    size_t need = 0, layer;
    for (layer = 0; layer < LAYERS; layer++) need += (size_t)SHAPE[layer][0] * (size_t)(SHAPE[layer][1] + 1);
    if (bytes != need * sizeof *weights) return -1;
    if ((size_t)SHAPE[0][1] > WALK_HISTORY * WALK_FRAME + 6 + sizeof ROBOT / sizeof ROBOT[0]) return -1;
    w->weights = weights;
    walk_reset(w);
    return 0;
}

void walk_reset(walk_t *w) {
    memset(w->action, 0, sizeof w->action);
    memset(w->asked, 0, sizeof w->asked);
    w->clock = 0.0f;
    w->started = 0;
}

/* Input in work[0]; returns the buffer that holds the output. */
static const float *network(walk_t *w) {
    const uint16_t *weight = w->weights;
    float *x = w->work[0], *y = w->work[1], *swap;
    size_t layer;
    for (layer = 0; layer < LAYERS; layer++) {
        const int rows = SHAPE[layer][0], columns = SHAPE[layer][1];
        const uint16_t *bias = weight + (size_t)rows * (size_t)columns;
        int r;
        for (r = 0; r < rows; r++, weight += columns) {
            const float sum = widen(bias[r]) + dot(weight, x, columns);
            y[r] = (layer + 1 == LAYERS || sum > 0.0f) ? sum : expm1f(sum);
        }
        weight = bias + rows;
        swap = x; x = y; y = swap;
    }
    return x;
}

void walk_step(walk_t *w, const float up[3], const float gyro[3], const float q[WALK_JOINTS],
               const float dq[WALK_JOINTS], const float command[3], float target[WALK_JOINTS]) {
    const float ramp = WALK_PERIOD / WALK_TIME / COMMAND_RAMP;
    const float angle = TWO_PI * w->clock / GAIT_PERIOD;
    const float *out;
    float frame[WALK_FRAME] = {0}, *input = w->work[0], moving = 0.0f;
    int i, k;

    for (k = 0; k < 3; k++) {
        frame[k] = -up[k];
        frame[3 + k] = gyro[k] * WALK_TIME;
    }
    for (i = 0; i < WALK_JOINTS; i++) {
        frame[6 + SLOT[i]] = (SIGN[i] * (q[i] - HOME[i]) - OFFSET[i]) * 1.5f;
        frame[6 + WALK_SLOTS + SLOT[i]] = SIGN[i] * dq[i] * WALK_TIME * 0.4f;
        frame[6 + 2 * WALK_SLOTS + SLOT[i]] = w->action[SLOT[i]] * 0.5f;
    }
    if (w->started) memmove(w->frames[1], w->frames[0], sizeof w->frames - sizeof w->frames[0]);
    for (k = 0; k < (w->started ? 1 : WALK_HISTORY); k++) memcpy(w->frames[k], frame, sizeof frame);
    w->started = 1;

    for (k = 0; k < 3; k++) {
        const float wanted = CAN[k] > 0.0f ? clamp(command[k], -1.0f, 1.0f) : 0.0f;
        w->asked[k] += clamp(wanted - w->asked[k], -ramp, ramp);
        if (fabsf(w->asked[k]) > 1e-3f) moving = 1.0f;
    }
    memcpy(input, w->frames, sizeof w->frames);
    input += WALK_HISTORY * WALK_FRAME;
    for (k = 0; k < 3; k++) input[k] = w->asked[k] * COMMAND_SCALE[k];
    input[3] = sinf(angle) * moving;
    input[4] = cosf(angle) * moving;
    input[5] = moving;
    memcpy(input + 6, ROBOT, sizeof ROBOT);

    out = network(w);
    for (k = 0; k < WALK_SLOTS; k++) w->action[k] = clamp(out[k] * ACTION_SCALE[k] + ACTION_OFFSET[k], -ACTION_LIMIT, ACTION_LIMIT);
    for (i = 0; i < WALK_JOINTS; i++) {
        const float bent = clamp(OFFSET[i] + SCALE[i] * w->action[SLOT[i]], LOW[i], HIGH[i]);
        target[i] = HOME[i] + SIGN[i] * bent;
    }
    w->clock = fmodf(w->clock + WALK_PERIOD / WALK_TIME, GAIT_PERIOD);
}
