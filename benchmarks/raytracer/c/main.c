// Single-threaded, binary64. Build without fast math or FMA contraction.
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

typedef struct { double x, y, z; } Vec3;
typedef struct { Vec3 center; double radius; int id; } Ball;
typedef struct { double t; int id; } Hit;

static const double t_min = 1e-6, shadow_eps = 1e-5;
static const Vec3 eye = {0, 0, 0}, light = {-0.48, 0.80, -0.36};
static const Vec3 up = {0, 1, 0}, highlight = {-0.36, 0.48, -0.80};
static const Ball balls[] = {
    {{ 0.40, -0.02, 5.85}, 1.23, 1},
    {{-1.12, -0.35, 4.30}, 0.90, 2},
    {{ 1.14, -0.69, 3.95}, 0.56, 3}
};
static const Vec3 albedo[] = {{0, 0, 0}, {31, 186, 186}, {255, 88, 61}, {255, 191, 47}};
static const Hit miss = {1e30, 0};

static Vec3 sub(Vec3 a, Vec3 b) {
    return (Vec3){a.x - b.x, a.y - b.y, a.z - b.z};
}

static Vec3 step(Vec3 p, double t, Vec3 d) {
    return (Vec3){p.x + t * d.x, p.y + t * d.y, p.z + t * d.z};
}

static double dot(Vec3 a, Vec3 b) {
    return (a.x * b.x + a.y * b.y) + a.z * b.z;
}

// Strict upper bound retains the first primitive at an exact tie.
static Hit consider(Hit best, double t, int id) {
    return t_min < t && t < best.t ? (Hit){t, id} : best;
}

static Hit sphere(Vec3 o, Vec3 d, double a, Ball b, Hit best) {
    Vec3 v = sub(b.center, o);
    double half = dot(v, d), c = dot(v, v) - b.radius * b.radius;
    double disc = half * half - a * c;
    if (disc < 0) return best;
    double root = sqrt(disc), near = (half - root) / a;
    return consider(best, t_min < near ? near : (half + root) / a, b.id);
}

static Hit trace(Vec3 o, Vec3 d) {
    Hit best = miss;
    double a = dot(d, d);
    for (int i = 0; i < 3; ++i) best = sphere(o, d, a, balls[i], best);
    if (d.y < 0) best = consider(best, (-1.25 - o.y) / d.y, 4);
    return best;
}

static int blocked(Vec3 p, Vec3 n) {
    return trace(step(p, shadow_eps, n), light).id != 0;
}

static int channel(double x) {
    return x < 0 ? 0 : x > 255 ? 255 : (int)nearbyint(x);
}

static int rgb(Vec3 v) {
    return (channel(v.x) * 256 + channel(v.y)) * 256 + channel(v.z);
}

static int pixel(int x, int y, int w, int h) {
    Vec3 d = {(2 * (x + 0.5) - w) / h, 0.78 - 2 * (y + 0.5) / h, 1.75};
    Hit hit = trace(eye, d);
    if (!hit.id) return rgb(step((Vec3){225, 239, 250}, d.y, (Vec3){-161, -96, -29}));
    Vec3 p = step(eye, hit.t, d), n, base;
    if (hit.id == 4) {
        n = up;
        base = step((Vec3){241, 249, 255}, d.y, (Vec3){48, 36, 17});
    } else {
        Ball b = balls[hit.id - 1];
        n = step(eye, 1 / b.radius, sub(p, b.center));
        base = albedo[hit.id];
    }
    double cosine = dot(n, light);
    int lit = cosine > 0 && !blocked(p, n);
    double k = lit ? 0.24 + 0.76 * cosine : 0.24;
    double s = dot(n, highlight);
    if (!lit || hit.id == 4 || s < 0) s = 0;
    for (int i = 0; i < 5; ++i) s *= s;
    s *= 105;
    return rgb(step((Vec3){s, s, s}, k, base));
}

static void probes(void) {
    Vec3 z = {0, 0, 1};
    Ball far = {{0, 0, 5}, 1, 1}, near = {{0, 0, 3}, 1, 2}, tie = {{0, 0, 4}, 2, 3};
    Hit a = sphere(eye, z, 1, far, miss), b = sphere(eye, z, 1, near, miss);
    printf("%d %d %d %d %d %d %d %d %d\n", trace(eye, up).id,
           sphere(eye, z, 1, near, a).id, sphere(eye, z, 1, far, b).id,
           sphere(eye, z, 1, tie, b).id,
           sphere(eye, z, 1, near, sphere(eye, z, 1, tie, miss)).id,
           blocked((Vec3){0.4, -1.25, 5.85}, up), blocked((Vec3){-5, -1.25, 2}, up),
           consider(miss, t_min, 1).id, sphere(near.center, z, 1, near, miss).id);
}

int main(int argc, char **argv) {
    if (argc != 3) return 2;
    int w = !strcmp(argv[1], "smoke") ? 96 : !strcmp(argv[1], "full") ? 1920 : 0;
    int h = w * 9 / 16;
    if (!w) return 2;
    if (!strcmp(argv[2], "probe")) {
        probes();
        return 0;
    }
    if (!strcmp(argv[2], "ppm")) {
        printf("P6\n%d %d\n255\n", w, h);
        for (int y = 0; y < h; ++y) {
            for (int x = 0; x < w; ++x) {
                int c = pixel(x, y, w, h);
                putchar(c >> 16);
                putchar((c >> 8) & 255);
                putchar(c & 255);
            }
        }
        return ferror(stdout) || fflush(stdout) != 0;
    }
    if (strcmp(argv[2], "check")) return 2;
    int64_t acc = 0;
    for (int y = 0; y < h; ++y)
        for (int x = 0; x < w; ++x)
            acc = (acc * 65599 + pixel(x, y, w, h)) % 1000000007;
    printf("%d\n", (int)acc);
    return 0;
}
