// Checks the JavaScript CORE implementation against R reference values.
// Run from the repository root:   node tools/check_web_model.mjs
import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
import vm from "node:vm";

const require = createRequire(import.meta.url);
const CORE = require("../docs/assets/js/core-model.js");

const ctx = {};
vm.runInNewContext(readFileSync("docs/assets/js/pi-grid.js", "utf8") + ";this.g=CORE_PI_GRID;", ctx);
const grid = ctx.g;

const cases = JSON.parse(readFileSync("tools/reference_cases.json", "utf8"));
let maxRel = 0, maxPI = 0, displayMismatch = 0;

const show = (p) => (p > 0.2 ? ">20%" : p < 0.001 ? "<0.1%" : (Math.round(p * 1000) / 10).toFixed(1));

for (const c of cases) {
  const p = CORE.risk(c);
  maxRel = Math.max(maxRel, Math.abs(p - c.risk) / c.risk);
  if (show(p) !== show(c.risk)) displayMismatch++;
  if (c.risk <= 0.2) {
    const iv = CORE.interval(p, grid);
    maxPI = Math.max(maxPI, Math.abs(iv.lower - c.lower), Math.abs(iv.upper - c.upper));
  }
}

console.log(`Cases:                         ${cases.length}`);
console.log(`Max relative error, risk:      ${maxRel.toExponential(2)}`);
console.log(`Max absolute error, interval:  ${maxPI.toExponential(2)}`);
console.log(`Displayed-value mismatches:    ${displayMismatch}`);

const ok = maxRel < 1e-9 && maxPI < 1e-4 && displayMismatch === 0;
console.log(ok ? "PASS" : "FAIL");
process.exit(ok ? 0 : 1);
