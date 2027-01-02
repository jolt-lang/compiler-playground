// Tier-2 scalar pow. Adapted from Blood 0.0.26 std/math/exp.blood
// (Copyright (c) 2026 Anomaly, MIT, see THIRD_PARTY_NOTICES.md).
// Keep the interpreter's rounding at every polynomial step. System pow
// can differ by an ulp, even for ordinary positive inputs.
#include <math.h>
#include <stdint.h>
#include <string.h>

extern double jolt_opt_pow(double x, double y);

#if defined(__aarch64__) || defined(__x86_64__)
#include "pow_tables.h"

#pragma clang fp contract(off)

static inline uint64_t bits(double x) {
    uint64_t u;
    memcpy(&u, &x, sizeof u);
    return u;
}

static inline double from_bits(uint64_t u) {
    double x;
    memcpy(&x, &u, sizeof x);
    return x;
}

// Keep coefficient loads compact on AArch64. Otherwise clang materializes
// several 64-bit literals with four integer instructions and a register move.
#if defined(__x86_64__)
__attribute__((target("fma")))
#else
__attribute__((minsize))
#endif
static double pow_fma(double x, double y) {
    uint64_t u = bits(x);
    uint64_t x_top = u >> 52;
    uint64_t y_exp = (bits(y) >> 52) & 2047;
    // 2^-32 <= x < 2^32 and 2^-128 <= |y| < 16. This keeps all nonzero
    // intermediates normal and |y log2(x)| <= 512. Let Blood handle the
    // identity shortcut, exceptional inputs and extreme scaling.
    if (x_top - (1023 - 32) >= 64 || y_exp - (1023 - 128) >= 132 || y == 1.0)
        return jolt_opt_pow(x, y);

    // Normalize around the nearest 1/128 bin, carrying into k at the top.
    uint64_t rounded = u + (UINT64_C(1) << 44);
    int k = (int)(rounded >> 52) - 1023;
    const double *bin = log_data[(rounded >> 45) & 127];
    double m = from_bits(u - ((uint64_t)k << 52));
    double p = m * bin[0];
    double r = p - 1.0;
    double tail = fma(m, bin[0], -p);
    double r2 = r * r;
    double r4 = r2 * r2;
    double square_error = fma(r, r, -r2);

    // These FMAs reproduce the split products in pow_pos64_norm. Both
    // reciprocals have 26 significant bits, and r (p near 1, |r| < 1/128)
    // has at most 46. The low-half products in the splits are thus exact.
    // Scaling by a power of two is also exact.
    double a = fma(-0.25, r, 1.0/3) + r2 * (1.0/5 - r * (1.0/6));
    double b = fma(-0.125, r, 1.0/7) + r2 * (1.0/9 - r * 0.1);
    double series = (r * r2) * (a + r4 * b);
    double h = fma(-0.5, r2, r);
    double l = fma(-0.5, r2, r - h)
             + (fma(-0.5, square_error, tail * ((1.0 - r) + r2)) + series);

    const double inv_ln2_hi = 0x1.7154768p0;
    double mh = h * inv_ln2_hi;
    double ml = fma(h, inv_ln2_hi, -mh)
              + (h * -0x1.6a3e80f444178p-27 + l * 0x1.71547652b82fep0);
    double kh = k + bin[1];
    double lh = kh + mh;
    double ll = (((kh - lh) + mh) + bin[2]) + ml;
    double logx = lh + ll;

    // Blood's two_prod64 splits both operands at 26 bits. Its low * low
    // can have 54 bits, so the exact FMA residual alone isn't equivalent.
    // In units of the operands' binades the first cross-term sum is a
    // multiple of 2^-77 smaller than 2^-24, and the second is smaller
    // still. Both are exact. Rounding low * low loses at most 2^-104,
    // or 2^-94 after scaling. Allow 2^-86 for this and rounding pe and pl.
    // Only use a reduced argument shared by both ends of the interval.
    double ph = y * logx;
    double pe = fma(y, logx, -ph);
    double pl = pe + y * ((lh - logx) + ll);
    const double shift = 0x1.8p46;
    double z = ph + shift;
    double delta = ph - (z - shift);
    double f = delta + (pl + 0x1p-86);
    if (f != delta + (pl - 0x1p-86))
        return jolt_opt_pow(x, y);

    // z encodes the nearest multiple of 1/64. The low six bits select
    // the table row and the next twelve give the signed power of two.
    double f2 = f * f;
    double e0 = 0x1.62e42fefa39efp-1 + f * 0x1.ebfbdff82c58fp-3;
    double e1 = 0x1.c6b08d704a0c0p-5 + f * 0x1.3b2ab6fba4e77p-7;
    double e2 = 0x1.5d87fe78a6731p-10 + f * 0x1.430912f86c787p-13;
    double poly = f * ((e0 + f2 * e1) + (f2 * f2) * e2);
    const double *scale = exp_data[bits(z) & 63];
    double result = scale[0] + (scale[0] * poly + scale[1]);
    return result * from_bits(((bits(z) >> 6) + 1023) << 52);
}
#endif

// Resolve once per math table. The cached code stays portable across CPUs.
typedef double (*pow_fn)(double, double);
pow_fn jolt_opt_pow_addr(void) {
#if defined(__aarch64__)
    return pow_fma;
#elif defined(__x86_64__)
    if (__builtin_cpu_supports("fma")) return pow_fma;
#endif
    return jolt_opt_pow;
}
