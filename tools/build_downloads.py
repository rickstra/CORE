"""Build the downloadable model code in docs/downloads/.

Run from the repository root:   python3 tools/build_downloads.py
Then validate:                  python3 tools/check_downloads.py

Inputs (not modified): calculator/CORE_all.R, calculator/PredictionIntervals.RData,
tools/reference_cases.json.
Outputs:
  docs/downloads/core_model.R      PredictCORE_full() from CORE_all.R + calculate_core() + run section
  docs/downloads/core_model.py     Python implementation
  docs/downloads/CORE_Stata.zip    calculate_core.ado + example do-file
  tools/stata_validation/          calculate_core.ado + core_validate.do + reference cases
  docs/downloads/core_model.xlsx   Excel workbook (calculator + batch sheet)
  docs/downloads/CORE_SAS.zip      %core_risk macro + example + validation files (not validated in SAS)
"""
import json, math, os, re, shutil, sys, zipfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
OUT = os.path.join(ROOT, "docs", "downloads")
os.makedirs(OUT, exist_ok=True)

KNOTS = {
    "age": (30.65, 39.27, 46.68, 56.16, 70.52),
    "AST": (0.21, 0.30, 0.37, 0.63, 1.81),
    "ALT": (0.15, 0.28, 0.43, 1.01, 2.66),
    "GGT": (0.14, 0.25, 0.39, 1.18, 5.0),
}
BETA = [
    -13.00009578, 0.60980873,
    0.11304760, -0.26559739, 0.53007135, -0.23699264,
    -0.04002686, 0.23812831, -0.37176718, -0.14079736,
    -0.96652829, 26.11194089, -79.41819012, 62.58544918,
    -0.62542781, 4.20000076, 16.03675909, -36.41540273,
    -0.52588932, 1.30767217, -4.81015945, 1.95395416,
    -0.26228717, 0.72371978, 1.33605173, -3.76002473,
    -0.24704669, -5.62259586, 26.06519108, -25.30405136,
    -0.03140536, -1.03656480, 5.35217631, -5.27551838,
    0.01526520, -0.07484819, 0.19591789, -0.17511797,
    -0.23356007, 0.81073184, -0.71781504,
    -0.86358788, 2.61912495, 4.39796651, -13.08487962,
    7.73735030, -21.15764757, 14.02740518,
    0.01375014, -0.82961745, -3.16116607, 7.65893291,
    -1.72353722, 5.50934118, -3.65492090,
    -0.03154256, 0.34739590, 0.26474348, -4.60623685,
    -6.32755773, 40.63303767, -43.48380371,
]
assert len(BETA) == 62

# Sanity check: coefficients and knots must match CORE_all.R exactly.
r_src = open(os.path.join(ROOT, "calculator", "CORE_all.R"), encoding="utf-8").read()
r_beta = [float(v) for v in re.findall(r"=\s*(-?\d+\.\d+)", r_src.split("beta <- c(")[1].split(")")[0])]
assert r_beta == BETA, "BETA differs from CORE_all.R"
for k, kn in KNOTS.items():
    m = re.search(k + r"\s*=\s*c\(([^)]*)\)", r_src)
    assert tuple(float(v) for v in m.group(1).split(",")) == kn, f"knots for {k} differ"

def num(x):
    return repr(float(x))

# ---------------------------------------------------------------- Python
py = open(os.path.join(ROOT, "tools", "templates", "core_model.py"), encoding="utf-8").read()

open(os.path.join(OUT, "core_model.py"), "w", encoding="utf-8").write(py)

# ---------------------------------------------------------------- Stata
def rcs_terms(x, knots, stub):
    """Stata lines generating the 3 nonlinear rcs terms of tempvar x."""
    t = knots; tk, tk1 = t[-1], t[-2]
    norm = (tk - t[0]) ** 2
    def p3(c):
        diff = f"`{x}'-{num(c)}" if c >= 0 else f"`{x}'+{num(-c)}"
        return f"cond(`{x}'>{num(c)},({diff})^3,0)"
    lines = []
    for j in range(3):
        a = (tk - t[j]) / (tk - tk1)
        b = (tk1 - t[j]) / (tk - tk1)
        expr = f"({p3(t[j])} - {num(a)}*{p3(tk1)} + {num(b)}*{p3(tk)}) / {num(norm)}"
        lines.append(f"gen double `{stub}{j + 2}' = {expr} if `touse'")
    return lines

body = []
body.append("gen double `a1' = `age' if `touse'")
body += rcs_terms("a1", KNOTS["age"], "a")
for stub, var, k in (("g", "ggt", "GGT"), ("s", "ast", "AST"), ("l", "alt", "ALT")):
    body.append(f"gen double `{stub}1' = ln(`{var}' / `div') if `touse'")
    body += rcs_terms(f"{stub}1", [math.log(v) for v in KNOTS[k]], stub)

# design terms in the order of BETA
def basis(s):
    return [f"`{s}{i}'" for i in range(1, 5)]
def ia(a, b):
    return [f"{a[0]}*{b[0]}"] + [f"{a[0]}*{v}" for v in b[1:]] + [f"{v}*{b[0]}" for v in a[1:]]
A, G, S, L = basis("a"), basis("g"), basis("s"), basis("l")
sx = "`sex'"
terms = (["1", sx] + A + [f"{v}*{sx}" for v in A] + G + S + L
         + [f"{v}*{sx}" for v in G] + [f"{v}*{sx}" for v in S] + [f"{v}*{sx}" for v in L]
         + ia(G, A) + ia(G, S) + ia(G, L) + ia(S, L))
assert len(terms) == 62
parts = [num(BETA[0])] + [f"{'+' if b >= 0 else '-'} {num(abs(b))}*{t}" for b, t in zip(BETA[1:], terms[1:])]
lp_lines = ["gen double `lp' = " + parts[0] + " ///"]
for i in range(1, len(parts), 4):
    chunk = " ".join(parts[i:i + 4])
    lp_lines.append("        " + chunk + (" ///" if i + 4 < len(parts) else " if `touse'"))
body += lp_lines
body.append("gen double `generate' = invlogit(`lp') if `touse'")

ado = r'''*! calculate_core 1.0.0  27nov2026
*! CORE - Cirrhosis Outcome Risk Estimator
*! Strandberg R, et al. BMJ 2025. doi:10.1136/bmj-2024-083182
*! https://core-model.com  |  https://github.com/rickstra/CORE
*
* Predicted 10-year risk of major adverse liver outcomes. Port of
* PredictCORE_full() in calculator/CORE_all.R (generated by tools/build_downloads.py).
*
* Usage:
*   calculate_core, age(varname) sex(varname) ast(varname) alt(varname) ggt(varname) ///
*       generate(newvar) [ul replace]
*   sex: 1 = male, 0 = female. Enzymes in microkat/L, or U/L with option ul.

program define calculate_core
    version 13
    syntax [if] [in], AGE(varname numeric) SEX(varname numeric) AST(varname numeric) ///
        ALT(varname numeric) GGT(varname numeric) GENerate(name) [UL REPLACE]

    if "`replace'" != "" capture drop `generate'
    confirm new variable `generate'

    marksample touse, novarlist
    markout `touse' `age' `sex' `ast' `alt' `ggt'

    quietly count if `touse' & !inlist(`sex', 0, 1)
    if r(N) > 0 {
        di as error "sex() must be coded 1 = male, 0 = female (`r(N)' observations are not)"
        exit 198
    }
    quietly count if `touse' & (`age' <= 0 | `ast' <= 0 | `alt' <= 0 | `ggt' <= 0)
    if r(N) > 0 {
        di as error "age, AST, ALT and GGT must be positive (`r(N)' observations are not)"
        exit 198
    }

    local div = 1
    if "`ul'" != "" local div = 60

    tempvar a1 a2 a3 a4 g1 g2 g3 g4 s1 s2 s3 s4 l1 l2 l3 l4 lp
    quietly {
''' + "\n".join("        " + l for l in body) + r'''
    }
    label variable `generate' "CORE 10-year risk of major adverse liver outcomes"
    quietly count if !missing(`generate')
    di as text "`generate': CORE 10-year risk computed for " as result r(N) as text " observations"
end
'''
stata_dir = os.path.join(ROOT, "tools", "stata_validation")
shutil.rmtree(stata_dir, ignore_errors=True)
os.makedirs(stata_dir)
open(os.path.join(stata_dir, "calculate_core.ado"), "w", newline="\n").write(ado)

cases = json.load(open(os.path.join(ROOT, "tools", "reference_cases.json")))
with open(os.path.join(stata_dir, "core_reference_cases.csv"), "w", newline="\n") as fh:
    fh.write("age,sex,ast,alt,ggt,risk_r\n")
    for c in cases:
        fh.write(f"{c['age']},{c['sex']},{c['AST']},{c['ALT']},{c['GGT']},{c['risk']!r}\n")

open(os.path.join(stata_dir, "core_validate.do"), "w", newline="\n").write(r'''* Checks calculate_core against values computed with CORE_all.R in R.
* Run from the folder containing calculate_core.ado and core_reference_cases.csv.
clear all
import delimited using core_reference_cases.csv, clear asdouble
calculate_core, age(age) sex(sex) ast(ast) alt(alt) ggt(ggt) generate(risk_stata)
gen double reldiff = abs(risk_stata - risk_r) / risk_r
summarize reldiff
assert reldiff < 1e-9
di as result "PASS: calculate_core matches R for all " _N " reference cases"

* Same cases in U/L
replace ast = ast * 60
replace alt = alt * 60
replace ggt = ggt * 60
calculate_core, age(age) sex(sex) ast(ast) alt(alt) ggt(ggt) generate(risk_ul) ul
assert abs(risk_ul - risk_r) / risk_r < 1e-9
di as result "PASS: U/L option"
''')

example_do = r"""* =============================================================================
* CORE (Cirrhosis Outcome Risk Estimator): calculate the 10-year risk of major
* adverse liver outcomes for the data currently loaded in Stata.
* Strandberg R, et al. BMJ 2025. doi:10.1136/bmj-2024-083182
*
* Before running:
*   1. Load your data (one row per person).
*   2. Make calculate_core.ado available to Stata, either by
*      - placing it in your current working directory (type pwd to see it), or
*      - copying it to your personal ado folder (type sysdir to see it; on a
*        Mac usually ~/Documents/Stata/ado/personal/), which makes
*        calculate_core available in every session.
*   3. Replace age, sex, ast, alt and ggt below with your own variable names.
*
* Coding of the inputs:
*   age : age in years
*   sex : numeric, 1 = male, 0 = female. Any other value (including a string
*         variable or 1/2 coding) stops with an error. Recode first if needed,
*         e.g. for 1 = male, 2 = female:
*             gen byte male = (sex == 1) if !missing(sex)
*         and then use sex(male) in the call below.
*   ast, alt, ggt : liver enzymes, all three in the SAME unit, either
*         U/L                -> use call 1 (with the ul option), or
*         microkat/L (ukat/L) -> use call 2 (without the ul option).
*         1 microkat/L = 60 U/L. Using the wrong call gives a wrong risk.
*
* The result is the variable core_risk holding the predicted risk (0-1); it is
* replaced if it already exists.
* Rows with missing inputs get a missing risk.
* =============================================================================

* Set the unit of your liver enzyme variables: "U/L" or "ukat/L"
local unit "U/L"

if "`unit'" == "U/L" {
    * Call 1: enzymes in U/L
    calculate_core, age(age) sex(sex) ast(ast) alt(alt) ggt(ggt) generate(core_risk) ul replace
}
else if "`unit'" == "ukat/L" {
    * Call 2: enzymes in microkat/L
    calculate_core, age(age) sex(sex) ast(ast) alt(alt) ggt(ggt) generate(core_risk) replace
}
else {
    di as error `"local unit must be "U/L" or "ukat/L""'
    exit 198
}

summarize core_risk
"""

with zipfile.ZipFile(os.path.join(OUT, "CORE_Stata.zip"), "w", zipfile.ZIP_DEFLATED) as z:
    z.writestr("CORE_Stata/calculate_core.ado", ado)
    z.writestr("CORE_Stata/calculate_core_example.do", example_do)

# ---------------------------------------------------------------- SAS (not validated in SAS)
def sas_rcs(x, knots, stub):
    t = knots; tk, tk1 = t[-1], t[-2]
    norm = (tk - t[0]) ** 2
    def p3(c):
        diff = f"{x}-{num(c)}" if c >= 0 else f"{x}+{num(-c)}"
        return f"max({diff}, 0)**3"
    out = []
    for j in range(3):
        a = (tk - t[j]) / (tk - tk1)
        b = (tk1 - t[j]) / (tk - tk1)
        out.append(f"_core_{stub}{j + 2} = ({p3(t[j])} - {num(a)}*{p3(tk1)} + {num(b)}*{p3(tk)}) / {num(norm)};")
    return out

sb = ["_core_a1 = &age;"] + sas_rcs("_core_a1", KNOTS["age"], "a")
for stub, var, k in (("g", "ggt", "GGT"), ("s", "ast", "AST"), ("l", "alt", "ALT")):
    sb.append(f"_core_{stub}1 = log(&{var} / _core_div);")
    sb += sas_rcs(f"_core_{stub}1", [math.log(v) for v in KNOTS[k]], stub)
sas_terms = [t.replace("`sex'", "&sex").replace("`", "_core_").replace("'", "") for t in terms]
sparts = [num(BETA[0])] + [f"{'+' if b >= 0 else '-'} {num(abs(b))}*{t}" for b, t in zip(BETA[1:], sas_terms[1:])]
sb.append("_core_lp = " + sparts[0])
for i in range(1, len(sparts), 4):
    sb.append("    " + " ".join(sparts[i:i + 4]) + (";" if i + 4 >= len(sparts) else ""))
sb.append("&gen = 1 / (1 + exp(-_core_lp));")

sas_code = r"""/*****************************************************************************
 CORE - Cirrhosis Outcome Risk Estimator: SAS macro (NOT VALIDATED IN SAS)

 Strandberg R, et al. BMJ 2025. doi:10.1136/bmj-2024-083182
 https://core-model.com  |  https://github.com/rickstra/CORE

 Predicted 10-year risk of major adverse liver outcomes. Port of
 PredictCORE_full() in calculator/CORE_all.R, generated by
 tools/build_downloads.py. The formulas were checked outside SAS, but this
 macro has not been run in SAS: run core_validate.sas before relying on it.

 Usage:
   %core_risk(data=mydata, out=scored, age=age, sex=sex,
              ast=ast, alt=alt, ggt=ggt, gen=core, ul=0);

   sex : 1 = male, 0 = female
   ast, alt, ggt : microkat/L (ul=0, default) or U/L (ul=1)
   gen : name of the new variable holding the risk (0-1)
 Observations with missing or invalid inputs get a missing risk.
*****************************************************************************/

%macro core_risk(data=, out=, age=age, sex=sex, ast=ast, alt=alt, ggt=ggt,
                 gen=core_risk, ul=0);
  %local div;
  %if &ul = 1 %then %let div = 60;
  %else %let div = 1;

  data &out;
    set &data end=_core_eof;
    retain _core_bad 0;
    drop _core_:;
    &gen = .;
    _core_div = &div;
    if nmiss(&age, &sex, &ast, &alt, &ggt) = 0 and &sex in (0, 1)
       and &age > 0 and &ast > 0 and &alt > 0 and &ggt > 0 then do;
""" + "\n".join("      " + l for l in sb) + r"""
    end;
    else _core_bad + 1;
    label &gen = "CORE 10-year risk of major adverse liver outcomes";
    if _core_eof and _core_bad > 0 then
      put "NOTE: core_risk: " _core_bad "observations had missing or invalid inputs (risk set to missing).";
  run;
%mend core_risk;
"""
sas_dir = os.path.join(ROOT, "tools", "_sas")
shutil.rmtree(sas_dir, ignore_errors=True)
os.makedirs(sas_dir)
open(os.path.join(sas_dir, "core_risk.sas"), "w", newline="\n").write(sas_code)
shutil.copy(os.path.join(stata_dir, "core_reference_cases.csv"), sas_dir)
open(os.path.join(sas_dir, "core_validate.sas"), "w", newline="\n").write(r"""/* Checks %core_risk against values computed with CORE_all.R in R.
   Set the path below to the folder containing these files. */
%let path = .;
%include "&path/core_risk.sas";

proc import datafile="&path/core_reference_cases.csv" out=ref dbms=csv replace;
  getnames=yes;
run;

%core_risk(data=ref, out=chk, age=age, sex=sex, ast=ast, alt=alt, ggt=ggt, gen=risk_sas);

data chk;
  set chk;
  reldiff = abs(risk_sas - risk_r) / risk_r;
  ast_ul = ast * 60; alt_ul = alt * 60; ggt_ul = ggt * 60;
run;
%core_risk(data=chk, out=chk, age=age, sex=sex, ast=ast_ul, alt=alt_ul, ggt=ggt_ul, gen=risk_ul, ul=1);

data _null_;
  set chk end=eof;
  retain maxdiff 0 maxdiff_ul 0;
  maxdiff = max(maxdiff, reldiff);
  maxdiff_ul = max(maxdiff_ul, abs(risk_ul - risk_r) / risk_r);
  if eof then do;
    put "Max relative difference vs R (microkat/L): " maxdiff e10.;
    put "Max relative difference vs R (U/L):        " maxdiff_ul e10.;
    if maxdiff < 1e-9 and maxdiff_ul < 1e-9 then put "PASS: core_risk matches R for all " _n_ "reference cases";
    else put "ERROR: core_risk does not match R";
  end;
run;
""")
open(os.path.join(sas_dir, "core_example.sas"), "w", newline="\n").write(r"""/* CORE example: one patient, enzymes in U/L */
%include "core_risk.sas";
data patient;
  input age sex ast alt ggt;
  datalines;
58 1 54 72 144
;
run;
%core_risk(data=patient, out=patient, age=age, sex=sex, ast=ast, alt=alt, ggt=ggt, gen=core, ul=1);
proc print data=patient; run;
/* Expected: core = 0.0605 (6.0%) */
""")
with zipfile.ZipFile(os.path.join(OUT, "CORE_SAS.zip"), "w", zipfile.ZIP_DEFLATED) as z:
    for fn in ("core_risk.sas", "core_example.sas", "core_validate.sas", "core_reference_cases.csv"):
        z.write(os.path.join(sas_dir, fn), f"CORE_SAS/{fn}")

# ---------------------------------------------------------------- R
# One file, laid out like the Stata version:
#   1. instructions,  2. PredictCORE_full() copied from CORE_all.R (left untouched)
#   without the start_age fallback and the prediction-interval line,
#   3. calculate_core() wrapper (checks inputs, handles units),
#   4. a section that runs it on the user's own data frame.
r_lines = r_src.rstrip("\n").split("\n")
assert r_lines[-1].strip() == 'load("PredictionIntervals.RData")'
r_func = "\n".join(r_lines[:-1]).rstrip() + "\n"
fallback = """  # 
  if (is.null(data$age)) {
    data$age <- data$start_age
  }
  
"""
assert fallback in r_func, "start_age fallback not found in CORE_all.R"
r_func = r_func.replace(fallback, "")

r_header = """# =============================================================================
# CORE (Cirrhosis Outcome Risk Estimator): calculate the 10-year risk of major
# adverse liver outcomes for a data frame already loaded in R.
# Strandberg R, et al. BMJ 2025. doi:10.1136/bmj-2024-083182
# Web calculator: https://core-model.com  |  https://github.com/rickstra/CORE
#
# Requirements: the rms package  -  install.packages("rms")
#
# Before running:
#   1. Load your data into R as a data frame (one row per person).
#   2. In the section at the end of this file, replace mydata with the name of
#      your data frame, and age, sex, ast, alt and ggt with your column names.
#   3. Set the unit of the liver enzymes, then source this file.
#
# Coding of the inputs:
#   age : age in years
#   sex : numeric, 1 = male, 0 = female. Any other value (including a
#         character or factor column, or 1/2 coding) stops with an error.
#         Recode first if needed, e.g. for 1 = male, 2 = female:
#             mydata$male <- ifelse(mydata$sex == 1, 1, 0)
#         and then use sex = "male" in the call below.
#   ast, alt, ggt : liver enzymes, all three in the SAME unit, either
#         U/L                 -> use call 1 (ul = TRUE), or
#         microkat/L (ukat/L) -> use call 2 (ul = FALSE).
#         1 microkat/L = 60 U/L. Using the wrong call gives a wrong risk.
#
# The result is the column core_risk holding the predicted risk (0-1); it is
# replaced if it already exists. Rows with missing inputs get NA.
#
# PredictCORE_full() below is the model function from calculator/CORE_all.R,
# unchanged apart from removing an unused fallback for a start_age column.
# =============================================================================

"""

r_wrapper = """

# calculate_core(): checks the inputs, converts the units and returns one
# predicted risk (0-1) per row of data.
calculate_core <- function(data, age = "age", sex = "sex", ast = "ast",
                           alt = "alt", ggt = "ggt", ul = FALSE) {
  vars <- c(age, sex, ast, alt, ggt)
  missing_vars <- setdiff(vars, names(data))
  if (length(missing_vars) > 0) {
    stop("Column(s) not found in data: ", paste(missing_vars, collapse = ", "))
  }
  s <- data[[sex]]
  if (!is.numeric(s) || any(!is.na(s) & !(s %in% c(0, 1)))) {
    stop("sex must be numeric and coded 1 = male, 0 = female")
  }
  for (v in c(age, ast, alt, ggt)) {
    if (!is.numeric(data[[v]])) stop(v, " must be numeric")
    if (any(data[[v]] <= 0, na.rm = TRUE)) stop(v, " must be positive")
  }
  div <- if (isTRUE(ul)) 60 else 1
  d <- data.frame(
    age = data[[age]],
    sex = factor(s, levels = 0:1),
    GGT = data[[ggt]] / div,
    AST = data[[ast]] / div,
    ALT = data[[alt]] / div
  )
  PredictCORE_full(d)
}


# ---- Calculate the risk for your data ---------------------------------------

# Set the unit of your liver enzyme columns: "U/L" or "ukat/L"
unit <- "U/L"

if (exists("mydata")) {
  if (unit == "U/L") {
    # Call 1: enzymes in U/L
    mydata$core_risk <- calculate_core(mydata, age = "age", sex = "sex",
                                       ast = "ast", alt = "alt", ggt = "ggt",
                                       ul = TRUE)
  } else if (unit == "ukat/L") {
    # Call 2: enzymes in microkat/L
    mydata$core_risk <- calculate_core(mydata, age = "age", sex = "sex",
                                       ast = "ast", alt = "alt", ggt = "ggt",
                                       ul = FALSE)
  } else {
    stop('unit must be "U/L" or "ukat/L"')
  }
  print(summary(mydata$core_risk))
} else {
  message("Data frame 'mydata' not found: load your data and replace mydata ",
          "with its name (see the instructions at the top of this file).")
}
"""
open(os.path.join(OUT, "core_model.R"), "w", newline="\n").write(r_header + r_func.rstrip() + "\n" + r_wrapper)
for old in ("CORE_R.zip",):
    if os.path.exists(os.path.join(OUT, old)):
        os.remove(os.path.join(OUT, old))

# ---------------------------------------------------------------- Excel
sys.path.insert(0, os.path.join(ROOT, "tools"))
import build_excel
build_excel.build(os.path.join(OUT, "core_model.xlsx"))

print("Wrote", sorted(os.listdir(OUT)))
