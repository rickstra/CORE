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
      renderWarnings(warnings);
      return;
    }

    if (age < AGE_RANGE[0]) warnings.push("Age is very low. The estimate may be unreliable below " + AGE_RANGE[0] + " years.");
    if (age > AGE_RANGE[1]) warnings.push("Age is very high. The estimate may be unreliable above " + AGE_RANGE[1] + " years.");
    Object.keys(LAB_MAX).forEach(function (k) {
      var limit = unit() === "ul" ? Math.round(LAB_MAX[k] * CORE.UL_PER_UKAT) : LAB_MAX[k];
      if (labs[k] > limit) warnings.push(LAB_NAME[k] + " is very high. The estimate may be unreliable above " + limit + " " + unitLabel() + ".");
    });

    var p = CORE.risk({ age: age, sex: sex, GGT: toUkat(labs.ggt), AST: toUkat(labs.ast), ALT: toUkat(labs.alt) });
    render(p);
    renderWarnings(warnings);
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

  // Download-code menu in the header
  var dlToggle = el("dl-toggle"), dlList = el("dl-list");
  function setMenu(open) {
    dlToggle.setAttribute("aria-expanded", open ? "true" : "false");
    dlList.hidden = !open;
  }
  dlToggle.addEventListener("click", function (e) {
    e.stopPropagation();
    var open = dlList.hidden;
    setMenu(open);
    if (open) dlList.querySelector("a").focus();
  });
  document.addEventListener("click", function (e) { if (!dlList.contains(e.target)) setMenu(false); });
  document.addEventListener("keydown", function (e) {
    if (dlList.hidden) return;
    var items = Array.prototype.slice.call(dlList.querySelectorAll("a"));
    var i = items.indexOf(document.activeElement);
    if (e.key === "Escape") { setMenu(false); dlToggle.focus(); }
    else if (e.key === "ArrowDown") { e.preventDefault(); items[(i + 1) % items.length].focus(); }
    else if (e.key === "ArrowUp") { e.preventDefault(); items[(i - 1 + items.length) % items.length].focus(); }
  });
  dlList.addEventListener("click", function () { setTimeout(function () { setMenu(false); }, 0); });

  update();
})();
