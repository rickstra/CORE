# -*- coding: utf-8 -*-
"""
CORE - Cirrhosis Outcome Risk Estimator (Python implementation)

Predicts the 10-year risk of major adverse liver outcomes (compensated or
decompensated cirrhosis, hepatocellular carcinoma, liver transplant or
liver-related death) from age, sex, AST, ALT and GGT.

Reference:
    Strandberg R, et al. Use of new CORE risk score to predict 10 year risk of
    liver cirrhosis in general population: population based cohort study.
    BMJ 2025. doi:10.1136/bmj-2024-083182
Web calculator: https://core-model.com
Source:         https://github.com/rickstra/CORE

This is a port of PredictCORE_full() in calculator/CORE_all.R and has been
checked against it (maximum relative difference < 1e-9 on 10,000 test cases).
Requires only the standard library. Works with Python 2.7 and Python 3.

Example
-------
>>> from core_model import core_risk
>>> p = core_risk(age=58, sex=1, ast=54, alt=72, ggt=144, units="U/L")
>>> round(p, 4)
0.0605

Inputs
------
age   : years
sex   : 1 = male, 0 = female
ast, alt, ggt : liver enzymes, in microkat/L (default) or U/L (units="U/L");
                1 microkat/L = 60 U/L.
Arguments may be scalars or equal-length sequences (lists, NumPy arrays,
pandas Series); sequences give a list of risks.
"""
from __future__ import division, print_function

import math

__all__ = ["core_risk", "core_linear_predictor"]

UL_PER_UKAT = 60.0

# Knot locations (microkat/L for enzymes; spline on log scale for enzymes)
KNOTS = {
    "age": (30.65, 39.27, 46.68, 56.16, 70.52),
    "AST": (0.21, 0.30, 0.37, 0.63, 1.81),
    "ALT": (0.15, 0.28, 0.43, 1.01, 2.66),
    "GGT": (0.14, 0.25, 0.39, 1.18, 5.0),
}
_LOG_KNOTS = {k: tuple(math.log(v) for v in kn) for k, kn in KNOTS.items() if k != "age"}

# Coefficients, in the order of beta in CORE_all.R
BETA = (
    -13.00009578, 0.60980873,                                    # intercept, sex
    0.11304760, -0.26559739, 0.53007135, -0.23699264,            # age
    -0.04002686, 0.23812831, -0.37176718, -0.14079736,           # age x sex
    -0.96652829, 26.11194089, -79.41819012, 62.58544918,         # GGT
    -0.62542781, 4.20000076, 16.03675909, -36.41540273,          # AST
    -0.52588932, 1.30767217, -4.81015945, 1.95395416,            # ALT
    -0.26228717, 0.72371978, 1.33605173, -3.76002473,            # GGT x sex
    -0.24704669, -5.62259586, 26.06519108, -25.30405136,         # AST x sex
    -0.03140536, -1.03656480, 5.35217631, -5.27551838,           # ALT x sex
    0.01526520, -0.07484819, 0.19591789, -0.17511797,            # GGT x age
    -0.23356007, 0.81073184, -0.71781504,
    -0.86358788, 2.61912495, 4.39796651, -13.08487962,           # GGT x AST
    7.73735030, -21.15764757, 14.02740518,
    0.01375014, -0.82961745, -3.16116607, 7.65893291,            # GGT x ALT
    -1.72353722, 5.50934118, -3.65492090,
    -0.03154256, 0.34739590, 0.26474348, -4.60623685,            # AST x ALT
    -6.32755773, 40.63303767, -43.48380371,
)


def _rcs(x, t):
    """Restricted cubic spline basis as in rms::rcs (5 knots, norm = 2)."""
    k = len(t)
    tk, tk1 = t[-1], t[-2]
    norm = (tk - t[0]) ** 2

    def p3(v):
        return v ** 3 if v > 0 else 0.0

    out = [x]
    for j in range(k - 2):
        out.append((p3(x - t[j])
                    - p3(x - tk1) * (tk - t[j]) / (tk - tk1)
                    + p3(x - tk) * (tk1 - t[j]) / (tk - tk1)) / norm)
    return out


def _ia(a, b):
    """rms %ia%: linear*linear, linear(a)*nonlinear(b), nonlinear(a)*linear(b)."""
    return [a[0] * b[0]] + [a[0] * v for v in b[1:]] + [v * b[0] for v in a[1:]]


def _lp_one(age, sex, ggt, ast, alt):
    if sex not in (0, 1):
        raise ValueError("sex must be 1 (male) or 0 (female)")
    for name, v in (("age", age), ("ggt", ggt), ("ast", ast), ("alt", alt)):
        if not (v > 0):
            raise ValueError("%s must be a positive number, got %r" % (name, v))
    A = _rcs(float(age), KNOTS["age"])
    G = _rcs(math.log(ggt), _LOG_KNOTS["GGT"])
    S = _rcs(math.log(ast), _LOG_KNOTS["AST"])
    L = _rcs(math.log(alt), _LOG_KNOTS["ALT"])
    x = ([1.0, float(sex)] + A + [v * sex for v in A] + G + S + L
         + [v * sex for v in G] + [v * sex for v in S] + [v * sex for v in L]
         + _ia(G, A) + _ia(G, S) + _ia(G, L) + _ia(S, L))
    return sum(xi * bi for xi, bi in zip(x, BETA))


def _is_seq(v):
    return hasattr(v, "__len__") and not isinstance(v, str)


def _apply(fn, age, sex, ggt, ast, alt, units):
    u = str(units).replace(" ", "").lower()
    if u in ("ukat", "ukat/l", "microkat/l", "microkat"):
        f = 1.0
    elif u in ("u/l", "ul", "iu/l"):
        f = 1.0 / UL_PER_UKAT
    else:
        raise ValueError('units must be "ukat" (microkat/L) or "U/L"')
    args = [age, sex, ggt, ast, alt]
    if any(_is_seq(a) for a in args):
        n = max(len(a) for a in args if _is_seq(a))
        args = [list(a) if _is_seq(a) else [a] * n for a in args]
        if any(len(a) != n for a in args):
            raise ValueError("all sequence arguments must have the same length")
        return [fn(a, s, g * f, t * f, l * f) for a, s, g, t, l in zip(*args)]
    return fn(age, sex, ggt * f, ast * f, alt * f)


def core_linear_predictor(age, sex, ast, alt, ggt, units="ukat"):
    """Linear predictor (log-odds) of the CORE model."""
    return _apply(_lp_one, age, sex, ggt, ast, alt, units)


def core_risk(age, sex, ast, alt, ggt, units="ukat"):
    """Predicted 10-year risk (0-1) of major adverse liver outcomes."""
    def one(*a):
        return 1.0 / (1.0 + math.exp(-_lp_one(*a)))
    return _apply(one, age, sex, ggt, ast, alt, units)


if __name__ == "__main__":
    p = core_risk(age=58, sex=1, ast=54, alt=72, ggt=144, units="U/L")
    print("10-year risk: {0:.1%}".format(p))
