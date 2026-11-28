/*
 * CORE – Cirrhosis Outcome Risk Estimator
 * JavaScript port of PredictCORE_full() in calculator/CORE_all.R.
 *
 * CORE_all.R is the reference implementation. This file mirrors it term by
 * term and is checked against it by tools/check_web_model.mjs, using the
 * reference values written by tools/export_for_web.R.
 *
 * Inputs: age (years), sex (1 = male, 0 = female), GGT, AST, ALT (µkat/L).
 * Output: predicted 10-year risk of major adverse liver outcomes (0–1).
 */
(function (root, factory) {
  if (typeof module === "object" && module.exports) module.exports = factory();
  else root.CORE = factory();
})(typeof self !== "undefined" ? self : this, function () {
  "use strict";

  // Knot locations (identical to kn in CORE_all.R)
  var KNOTS = {
    age: [30.65, 39.27, 46.68, 56.16, 70.52],
    AST: [0.21, 0.30, 0.37, 0.63, 1.81],
    ALT: [0.15, 0.28, 0.43, 1.01, 2.66],
    GGT: [0.14, 0.25, 0.39, 1.18, 5.0]
  };

  // Coefficients, in the same order as beta in CORE_all.R
  var BETA = [
    -13.00009578, 0.60980873,                                   // alpha, sex
    0.11304760, -0.26559739, 0.53007135, -0.23699264,           // age
    -0.04002686, 0.23812831, -0.37176718, -0.14079736,          // age x sex
    -0.96652829, 26.11194089, -79.41819012, 62.58544918,        // GGT
    -0.62542781, 4.20000076, 16.03675909, -36.41540273,         // AST
    -0.52588932, 1.30767217, -4.81015945, 1.95395416,           // ALT
    -0.26228717, 0.72371978, 1.33605173, -3.76002473,           // GGT x sex
    -0.24704669, -5.62259586, 26.06519108, -25.30405136,        // AST x sex
    -0.03140536, -1.03656480, 5.35217631, -5.27551838,          // ALT x sex
    0.01526520, -0.07484819, 0.19591789, -0.17511797,           // GGT x age (GGT*age, GGT*age', GGT*age'', GGT*age''')
    -0.23356007, 0.81073184, -0.71781504,                       //            (GGT'*age, GGT''*age, GGT'''*age)
    -0.86358788, 2.61912495, 4.39796651, -13.08487962,          // GGT x AST
    7.73735030, -21.15764757, 14.02740518,
    0.01375014, -0.82961745, -3.16116607, 7.65893291,           // GGT x ALT
    -1.72353722, 5.50934118, -3.65492090,
    -0.03154256, 0.34739590, 0.26474348, -4.60623685,           // AST x ALT
    -6.32755773, 40.63303767, -43.48380371
  ];

  /* Restricted cubic spline basis as in rms::rcs (rcspline.eval, norm = 2):
     returns [x, x', x'', x'''] for 5 knots. */
  function rcs(x, knots) {
    var k = knots.length, t = knots;
    var tk = t[k - 1], tk1 = t[k - 2];
    var norm = Math.pow(tk - t[0], 2);
    var p3 = function (v) { return v > 0 ? v * v * v : 0; };
    var out = [x];
    for (var j = 0; j < k - 2; j++) {
      out.push((p3(x - t[j])
        - p3(x - tk1) * (tk - t[j]) / (tk - tk1)
        + p3(x - tk) * (tk1 - t[j]) / (tk - tk1)) / norm);
    }
    return out;
  }

  /* rms %ia% between two splines: linear*linear, linear(a)*nonlinear(b),
     nonlinear(a)*linear(b). Doubly nonlinear products are excluded. */
  function ia(a, b) {
    var out = [a[0] * b[0]], i;
    for (i = 1; i < b.length; i++) out.push(a[0] * b[i]);
    for (i = 1; i < a.length; i++) out.push(a[i] * b[0]);
    return out;
  }

  function scale(v, s) { return v.map(function (x) { return x * s; }); }

  function logKnots(kn) { return kn.map(Math.log); }

  /** Linear predictor. sex: 1 = male, 0 = female. Lab values in µkat/L. */
  function linearPredictor(d) {
    var sex = d.sex === 1 || d.sex === "1" ? 1 : 0;
    var A = rcs(d.age, KNOTS.age);
    var G = rcs(Math.log(d.GGT), logKnots(KNOTS.GGT));
    var S = rcs(Math.log(d.AST), logKnots(KNOTS.AST));
    var L = rcs(Math.log(d.ALT), logKnots(KNOTS.ALT));

    var x = [1, sex].concat(
      A, scale(A, sex),
      G, S, L,
      scale(G, sex), scale(S, sex), scale(L, sex),
      ia(G, A), ia(G, S), ia(G, L), ia(S, L)
    );
    if (x.length !== BETA.length) throw new Error("Design/coefficient length mismatch");
    var lp = 0;
    for (var i = 0; i < x.length; i++) lp += x[i] * BETA[i];
    return lp;
  }

  function risk(d) {
    return 1 / (1 + Math.exp(-linearPredictor(d)));
  }

  /* Prediction interval, approximating PI() from PredictionIntervals.RData
     (two loess fits) by linear interpolation on a dense grid exported from R. */
  function interval(p, grid) {
    grid = grid || (typeof CORE_PI_GRID !== "undefined" ? CORE_PI_GRID : null);
    if (!grid) return null;
    var P = grid.p, n = P.length;
    var x = Math.min(Math.max(p, P[0]), P[n - 1]);
    var i = Math.min(Math.floor((x - P[0]) / grid.step), n - 2);
    var w = (x - P[i]) / (P[i + 1] - P[i]);
    var lo = grid.lower[i] + w * (grid.lower[i + 1] - grid.lower[i]);
    var hi = grid.upper[i] + w * (grid.upper[i + 1] - grid.upper[i]);
    return { lower: Math.max(lo, 0), upper: Math.min(hi, 1) };
  }

  return {
    KNOTS: KNOTS,
    BETA: BETA,
    rcs: rcs,
    linearPredictor: linearPredictor,
    risk: risk,
    interval: interval,
    UL_PER_UKAT: 60 // 1 µkat/L = 60 U/L
  };
});
