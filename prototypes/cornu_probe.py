#!/usr/bin/env python3
"""Independent G2 Hermite easement solver, tested against stored xtrkcad output.

Curve: curvature is a cubic polynomial of normalised arc length u in [0, 1]:
    k(u) = k0 + a u + b u^2 + c u^3,  c fixed by k(1) = k1
    theta(u) = theta0 + L (k0 u + a u^2/2 + b u^3/3 + c u^4/4)
Unknowns L, a, b are found from end position (x, y) and end heading.
Written from this mathematical statement; uses no Spiro code.

Reference: the W3 Bezier control points xtrkcad cached in each CORNU record.
"""
import glob
import math
import os
import sys

import numpy as np
from scipy.optimize import least_squares

NODES, WEIGHTS = np.polynomial.legendre.leggauss(48)
U = (NODES + 1) / 2
W = WEIGHTS / 2


def theta(u, th0, k0, L, a, b, c):
    return th0 + L * (k0 * u + a * u**2 / 2 + b * u**3 / 3 + c * u**4 / 4)


def endpoint(th0, k0, L, a, b, c):
    t = theta(U, th0, k0, L, a, b, c)
    return L * np.sum(W * np.cos(t)), L * np.sum(W * np.sin(t))


def solve(p0, th0, k0, p1, th1, k1):
    dx, dy = p1[0] - p0[0], p1[1] - p0[1]
    chord = math.hypot(dx, dy)

    def resid(v, turn):
        L, a, b = v
        c = k1 - k0 - a - b
        x, y = endpoint(th0, k0, L, a, b, c)
        return [(x - dx) / chord, (y - dy) / chord,
                theta(1.0, th0, k0, L, a, b, c) - turn]

    base = (th1 - th0 + math.pi) % (2 * math.pi) - math.pi
    best = None
    for wind in (0, 2 * math.pi, -2 * math.pi):
        turn = th0 + base + wind
        for scale in (1.0, 1.2, 1.6, 2.5):
            L0 = chord * scale
            mean_k = (turn - th0) / L0
            a0 = 6 * (mean_k - (k0 + k1) / 2)
            start = [L0, a0 + k1 - k0, -a0]
            r = least_squares(resid, start, args=(turn,),
                              bounds=([chord * .999, -np.inf, -np.inf],
                                      [chord * 12, np.inf, np.inf]),
                              xtol=1e-12, ftol=1e-12, gtol=1e-12)
            if np.max(np.abs(r.fun)) < 1e-7:
                L, a, b = r.x
                c = k1 - k0 - a - b
                u = np.linspace(0, 1, 400)
                ku = k0 + a * u + b * u**2 + c * u**3
                energy = np.mean(ku**2) * L     # bending energy, lowest wins
                if best is None or energy < best[0]:
                    best = (energy, L, a, b, c)
    return best


def polyline(p0, th0, k0, L, a, b, c, n=3000):
    u = np.linspace(0, 1, n)
    t = theta(u, th0, k0, L, a, b, c)
    du = L / (n - 1)
    x = p0[0] + np.concatenate(([0], np.cumsum((np.cos(t[1:]) + np.cos(t[:-1])) / 2 * du)))
    y = p0[1] + np.concatenate(([0], np.cumsum((np.sin(t[1:]) + np.sin(t[:-1])) / 2 * du)))
    return np.stack((x, y), 1)


def signed_k(pos, travel, r, centre):
    """Compass angles: heading vector (sin a, cos a). Left of travel is +k."""
    if r == 0:
        return 0.0
    hx, hy = math.sin(travel), math.cos(travel)
    cx, cy = centre[0] - pos[0], centre[1] - pos[1]
    return (1 / r) * (1 if hx * cy - hy * cx > 0 else -1)


def records(root):
    seen = set()
    for path in sorted(glob.glob(os.path.join(root, "*.xt[ci]"))):
        with open(path, encoding="latin-1") as f:
            lines = f.read().split("\n")
        for i, line in enumerate(lines):
            if not line.startswith("CORNU "):
                continue
            head = line.split()
            key = tuple(head[8:20])
            if key in seen:
                continue
            seen.add(key)
            bez = []
            j = i + 1
            while lines[j].strip() != "END$SEGS":
                f2 = lines[j].split()
                if f2 and f2[0] == "W3":
                    bez.append(np.array(f2[-8:], float).reshape(4, 2))
                j += 1
            nums = [float(x) for x in head[8:20]]
            yield os.path.basename(path), head[1], nums, bez


def main(root):
    t = np.linspace(0, 1, 9)[:, None]
    results, failed, nobez = [], [], 0
    for name, tid, n, bez in records(root):
        x0, y0, a0, r0, cx0, cy0, x1, y1, a1, r1, cx1, cy1 = n
        if not bez:
            nobez += 1
            continue
        # Stored angles point outward; compass to math heading conversion.
        travel0 = math.radians(a0 + 180)
        travel1 = math.radians(a1)
        k0 = signed_k((x0, y0), travel0, r0, (cx0, cy0))
        k1 = signed_k((x1, y1), travel1, r1, (cx1, cy1))
        th0, th1 = math.pi / 2 - travel0, math.pi / 2 - travel1
        sol = solve((x0, y0), th0, k0, (x1, y1), th1, k1)
        if sol is None:
            failed.append((name, tid))
            continue
        _, L, a, b, c = sol
        curve = polyline((x0, y0), th0, k0, L, a, b, c)
        worst = 0.0
        for B in bez:
            p = ((1 - t)**3 * B[0] + 3 * (1 - t)**2 * t * B[1]
                 + 3 * (1 - t) * t**2 * B[2] + t**3 * B[3])
            d = np.sqrt(((p[:, None, :] - curve[None, :, :])**2).sum(2)).min(1)
            worst = max(worst, float(d.max()))
        results.append((worst, name, tid, L, len(bez)))

    d = np.array([r[0] for r in results])
    print(f"unique CORNU {len(results) + len(failed) + nobez}; compared {len(d)}; "
          f"no W3 data {nobez}; unsolved {len(failed)}")
    for q in (50, 90, 99, 100):
        print(f"  p{q}: {np.percentile(d, q):.5f} in")
    for lim in (0.001, 0.005, 0.02, 0.1):
        print(f"  within {lim} in: {(d <= lim).sum()} ({100 * (d <= lim).mean():.1f}%)")
    print("worst:", [(round(r[0], 3), r[1], r[2], round(r[3], 1), r[4])
                     for r in sorted(results, reverse=True)[:6]])
    print("unsolved sample:", failed[:6])


main(sys.argv[1])
