/* CORE calculator – UI. The model itself is in core-model.js. */
(function () {
  "use strict";

  var form = document.getElementById("core-form");
  var el = function (id) { return document.getElementById(id); };
  var resultCard = el("result");

  // Plausibility limits, as in the Shiny app (lab limits in µkat/L)
  var AGE_RANGE = [20, 80];
  var LAB_MAX = { ggt: 25, ast: 12, alt: 20 };
  var LAB_NAME = { ggt: "GGT", ast: "AST", alt: "ALT" };

  // Log scale shown in the result card
  var SCALE_MIN = 0.001, SCALE_MAX = 0.2;
  var TICKS = [0.001, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2];

  function pos(p) {
    var x = (Math.log(Math.max(p, SCALE_MIN)) - Math.log(SCALE_MIN)) /
            (Math.log(SCALE_MAX) - Math.log(SCALE_MIN));
    return Math.min(Math.max(x, 0), 1) * 100;
  }

  function pct(p) {
    var v = Math.round(p * 1000) / 10;
    return v.toFixed(1) + "%";
  }

  function tickLabel(p) { return (p * 100).toString() + "%"; }

  // Build scale ticks
  el("scale-ticks").innerHTML = TICKS.map(function (t) {
    return '<span style="left:' + pos(t) + '%">' + tickLabel(t) + "</span>";
  }).join("");

  /** Parse a number, accepting decimal comma. Returns NaN if empty/invalid. */
  function parse(str) {
    var s = String(str || "").trim().replace(/\s/g, "").replace(",", ".");
    if (s === "" || !/^\d*\.?\d+$|^\d+\.$/.test(s)) return NaN;
    return parseFloat(s);
  }

  function unit() { return form.unit.value; }               // "ukat" | "ul"
  function unitLabel() { return unit() === "ul" ? "U/L" : "µkat/L"; }
  function toUkat(v) { return unit() === "ul" ? v / CORE.UL_PER_UKAT : v; }

  function setFieldMsg(id, text) {
    el(id + "-msg").textContent = text || "";
    el(id).closest(".field").classList.toggle("invalid", !!text);
  }

  var touched = {};

  function readField(id, name) {
    var raw = el(id).value;
    var v = parse(raw);
    var err = "";
    if (raw.trim() === "") v = NaN;
    else if (isNaN(v)) err = name + " must be a number.";
    else if (v <= 0) { err = name + " must be greater than 0."; v = NaN; }
    setFieldMsg(id, touched[id] ? err : "");
    return v;
  }

  function update() {
    document.querySelectorAll("[data-unit]").forEach(function (n) { n.textContent = unitLabel(); });

    var age = readField("age", "Age");
    var labs = { ggt: readField("ggt", "GGT"), ast: readField("ast", "AST"), alt: readField("alt", "ALT") };
    var sex = parseInt(form.sex.value, 10);

    var complete = !isNaN(age) && !isNaN(labs.ggt) && !isNaN(labs.ast) && !isNaN(labs.alt);
    var warnings = [];

    if (!complete) {
      render(null);
      renderDrivers(null);
      renderWarnings(warnings);
      return;
    }

    if (age < AGE_RANGE[0]) warnings.push("Age is very low. The estimate may be unreliable below " + AGE_RANGE[0] + " years.");
    if (age > AGE_RANGE[1]) warnings.push("Age is very high. The estimate may be unreliable above " + AGE_RANGE[1] + " years.");
    Object.keys(LAB_MAX).forEach(function (k) {
      var limit = unit() === "ul" ? Math.round(LAB_MAX[k] * CORE.UL_PER_UKAT) : LAB_MAX[k];
      if (labs[k] > limit) warnings.push(LAB_NAME[k] + " is very high. The estimate may be unreliable above " + limit + " " + unitLabel() + ".");
    });

    var inp = { age: age, sex: sex, GGT: toUkat(labs.ggt), AST: toUkat(labs.ast), ALT: toUkat(labs.alt) };
    var p = CORE.risk(inp);
    render(p);
    renderDrivers(inp, p);
    renderWarnings(warnings);
  }


  // ---- Drivers: which inputs push the risk up? ---------------------------------
  // Shown when the risk is above 1%. Each input is set to its median in the
  // development cohort (middle spline knot in CORE_all.R); the smallest set of
  // inputs that brings the estimate below 0.5% is marked as the drivers.
  var TYPICAL = { age: 46.68, AST: 0.37, ALT: 0.43, GGT: 0.39 };   // years, microkat/L
  var DRV_TRIGGER = 0.01, DRV_TARGET = 0.005;
  var DRV_KEYS = ["age", "AST", "ALT", "GGT"];
  var DRV_LABEL = { age: "Age", AST: "AST", ALT: "ALT", GGT: "GGT" };

  function withTypical(inp, keys) {
    var o = { age: inp.age, sex: inp.sex, AST: inp.AST, ALT: inp.ALT, GGT: inp.GGT };
    keys.forEach(function (k) { o[k] = TYPICAL[k]; });
    return o;
  }

  function findDrivers(inp) {
    var singles = DRV_KEYS.map(function (k) { return { key: k, risk: CORE.risk(withTypical(inp, [k])) }; });
    var best = null;
    for (var size = 1; size <= DRV_KEYS.length && !best; size++) {
      for (var mask = 1; mask < 16; mask++) {
        var keys = DRV_KEYS.filter(function (k, i) { return mask & (1 << i); });
        if (keys.length !== size) continue;
        var r = CORE.risk(withTypical(inp, keys));
        if (r < DRV_TARGET && (!best || r < best.risk)) best = { keys: keys, risk: r };
      }
    }
    return { singles: singles, best: best };
  }

  // Sentence naming the drivers, ordered by how much each one alone lowers the risk.
  function driverPhrase(k, inp) {
    var up = inp[k] > TYPICAL[k];
    if (k === "age") return (up ? "advanced " : "younger ") + "<strong>age</strong>";
    return (up ? "elevated " : "low ") + "<strong>" + DRV_LABEL[k] + "</strong>";
  }
  function joinAnd(a) { return a.length < 2 ? a.join("") : a.slice(0, -1).join(", ") + " and " + a[a.length - 1]; }

  function renderDrivers(inp, p) {
    var box = el("drivers-card");
    if (!inp || p <= DRV_TRIGGER) { box.hidden = true; el("drivers").textContent = ""; return; }
    var res = findDrivers(inp);
    if (!res.best) { box.hidden = true; return; }
    var single = {};
    res.singles.forEach(function (s) { single[s.key] = s.risk; });
    var keys = res.best.keys.slice().sort(function (a, b) { return single[a] - single[b]; });
    // Group liver tests with the same direction: "elevated AST and GGT"
    var labs = keys.filter(function (k) { return k !== "age"; });
    var groups = {};
    labs.forEach(function (k) {
      var w = inp[k] > TYPICAL[k] ? "elevated" : "low";
      (groups[w] = groups[w] || []).push("<strong>" + DRV_LABEL[k] + "</strong>");
    });
    var parts = Object.keys(groups).map(function (w) { return w + " " + joinAnd(groups[w]); });
    if (keys.indexOf("age") >= 0) parts.push(driverPhrase("age", inp));
    // "elevated GGT and advanced age"; "elevated AST and GGT, and advanced age"
    var nested = parts.some(function (t) { return t.indexOf(" and ") >= 0; });
    var text = parts.length > 1 && nested
      ? parts.slice(0, -1).join(", ") + ", and " + parts[parts.length - 1]
      : joinAnd(parts);
    el("drivers").innerHTML = "The increased risk is attributable to " + text + ".";   // fixed labels only, no user input
    box.hidden = false;
  }

  var lastText = "";

  function render(p) {
    var value = el("risk-value"), interval = el("risk-interval");
    var band = el("scale-band"), dot = el("scale-dot");
    resultCard.classList.toggle("empty", p === null);
    resultCard.classList.toggle("has-value", p !== null);
    el("copy").disabled = p === null;

    if (p === null) {
      value.textContent = "–";
      interval.textContent = "Enter age and all three liver tests to see the estimate.";
      lastText = "";
      return;
    }

    var iv = CORE.interval(Math.min(p, SCALE_MAX));
    if (p > SCALE_MAX) {
      value.textContent = ">20%";
      interval.textContent = "The estimated risk is above 20%.";
    } else if (p < SCALE_MIN) {
      value.textContent = "<0.1%";
      interval.textContent = "The estimated risk is below 0.1%.";
    } else {
      value.textContent = pct(p);
      interval.textContent = "95% prediction interval: " + pct(iv.lower).replace("%", "") + "–" + pct(iv.upper);
    }

    dot.style.left = pos(p) + "%";
    var lo = p < SCALE_MIN || p > SCALE_MAX ? pos(p) : pos(iv.lower);
    var hi = p < SCALE_MIN || p > SCALE_MAX ? pos(p) : pos(iv.upper);
    band.style.left = lo + "%";
    band.style.width = (hi - lo) + "%";

    lastText = "CORE 10-year risk of major adverse liver outcomes: " + value.textContent +
      (p >= SCALE_MIN && p <= SCALE_MAX ? " (" + interval.textContent.toLowerCase() + ")" : "") +
      ". Inputs: age " + el("age").value + " y, " + (form.sex.value === "1" ? "male" : "female") +
      ", AST " + el("ast").value + ", ALT " + el("alt").value + ", GGT " + el("ggt").value + " " + unitLabel() + ".";
  }

  function renderWarnings(list) {
    el("warnings").innerHTML = list.map(function (w) { return "<li>" + w + "</li>"; }).join("");
  }

  form.addEventListener("input", update);
  form.addEventListener("change", update);
  ["age", "ggt", "ast", "alt"].forEach(function (id) {
    el(id).addEventListener("blur", function () { touched[id] = true; update(); });
  });
  form.addEventListener("submit", function (e) { e.preventDefault(); });
  form.addEventListener("reset", function () {
    touched = {};
    setTimeout(update, 0);
  });

  el("copy").addEventListener("click", function () {
    if (!lastText || !navigator.clipboard) return;
    var btn = this;
    navigator.clipboard.writeText(lastText).then(function () {
      btn.textContent = "Copied";
      setTimeout(function () { btn.textContent = "Copy result"; }, 1600);
    });
  });

  update();
})();
