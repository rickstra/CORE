"""Validate the downloadable Python and Stata code against R reference values.

Run from the repository root:   python3 tools/check_downloads.py

Excel:  recalculates the workbook with LibreOffice (if installed) on all cases.
R:      sources docs/downloads/core_model.R next to calculator/CORE_all.R and
        checks that the function and its predictions are identical (needs R + rms).
Python: imports docs/downloads/core_model.py and compares it with the values
        computed by CORE_all.R (tools/reference_cases.json).
Stata:  Stata is not needed. The arithmetic in calculate_core.ado is executed by a
        small interpreter for the subset of Stata it uses (gen with + - * / ^,
        ln, cond, invlogit and local macros). Stata's own parsing is NOT tested
        here: run tools/stata_validation/core_validate.do in Stata for that.
SAS:    Same approach as Stata, for the arithmetic in core_risk.sas only. The macro
        has not been run in SAS: run core_validate.sas (inside CORE_SAS.zip).
"""
import importlib.util, io, json, math, os, re, sys, zipfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
cases = json.load(open(os.path.join(ROOT, "tools", "reference_cases.json")))
ok = True

def report(name, cond, detail):
    global ok
    ok &= bool(cond)
    print(f"{'PASS' if cond else 'FAIL'}  {name}: {detail}")

# ------------------------------------------------------------------ Python
spec = importlib.util.spec_from_file_location("core_model", os.path.join(ROOT, "docs", "downloads", "core_model.py"))
cm = importlib.util.module_from_spec(spec); spec.loader.exec_module(cm)

rel = max(abs(cm.core_risk(c["age"], c["sex"], c["AST"], c["ALT"], c["GGT"]) - c["risk"]) / c["risk"] for c in cases)
report("Python risk (microkat/L)", rel < 1e-9, f"max relative error {rel:.2e} over {len(cases)} cases")

rel = max(abs(cm.core_risk(c["age"], c["sex"], c["AST"] * 60, c["ALT"] * 60, c["GGT"] * 60, units="U/L") - c["risk"]) / c["risk"] for c in cases)
report("Python risk (U/L)", rel < 1e-9, f"max relative error {rel:.2e}")

vec = cm.core_risk([c["age"] for c in cases], [c["sex"] for c in cases], [c["AST"] for c in cases],
                   [c["ALT"] for c in cases], [c["GGT"] for c in cases])
rel = max(abs(v - c["risk"]) / c["risk"] for v, c in zip(vec, cases))
report("Python vectorised input", rel < 1e-9, f"max relative error {rel:.2e}")

try:
    import numpy as np, pandas as pd
    df = pd.DataFrame(cases)
    v = np.array(cm.core_risk(df.age, df.sex, df.AST.values, df.ALT, df.GGT))
    report("Python with pandas/NumPy input", np.max(np.abs(v - df.risk) / df.risk) < 1e-9, "Series and arrays accepted")
except ImportError:
    pass

bad = 0
for args in ((50, 2, 1, 1, 1), (0, 1, 1, 1, 1), (50, 1, -1, 1, 1)):
    try:
        cm.core_risk(*args); bad += 1
    except ValueError:
        pass
report("Python input checks", bad == 0, "invalid sex / non-positive values raise ValueError")

# ------------------------------------------------------------------ Stata
z = zipfile.ZipFile(os.path.join(ROOT, "docs", "downloads", "CORE_Stata.zip"))
ado = z.read("CORE_Stata/calculate_core.ado").decode()
block = ado.split("quietly {", 1)[1].split("\n    }\n", 1)[0]
block = re.sub(r"\s*///\s*\n\s*", " ", block)          # join continuation lines
stmts = [l.strip() for l in block.strip().splitlines() if l.strip()]

parsed = []
for s in stmts:
    m = re.fullmatch(r"gen double `(\w+)' = (.+) if `touse'", s)
    assert m, f"unexpected Stata statement: {s[:80]}"
    assert s.count("(") == s.count(")"), "unbalanced parentheses"
    assert s.count("`") == s.count("'"), "unbalanced macro quotes"
    expr = m.group(2)
    expr = re.sub(r"`(\w+)'", r"V['\1']", expr).replace("^", "**")
    expr = expr.replace("ln(", "log(").replace("invlogit(", "invlogit(")
    parsed.append((m.group(1), compile(expr, "<stata>", "eval")))

env = {"log": math.log, "cond": lambda a, b, c: b if a else c,
       "invlogit": lambda x: 1 / (1 + math.exp(-x))}

def stata_risk(c, div):
    V = {"age": c["age"], "sex": c["sex"], "ast": c["AST"] * div, "alt": c["ALT"] * div,
         "ggt": c["GGT"] * div, "div": div, "touse": 1}
    for name, code in parsed:
        V["generate" if name == "generate" else name] = eval(code, env, {"V": V})
    return V["generate"]

rel = max(abs(stata_risk(c, 1) - c["risk"]) / c["risk"] for c in cases)
report("Stata arithmetic (microkat/L)", rel < 1e-9, f"max relative error {rel:.2e} over {len(cases)} cases")
rel = max(abs(stata_risk(c, 60) - c["risk"]) / c["risk"] for c in cases)
report("Stata arithmetic (ul option)", rel < 1e-9, f"max relative error {rel:.2e}")

names = sorted(z.namelist())
report("Stata download contents", names == ["CORE_Stata/calculate_core.ado", "CORE_Stata/calculate_core_example.do"]
       and "program define calculate_core" in ado
       and ado == open(os.path.join(ROOT, "tools", "stata_validation", "calculate_core.ado")).read(),
       "calculate_core.ado + calculate_core_example.do; .ado identical to tools/stata_validation copy")
csv = open(os.path.join(ROOT, "tools", "stata_validation", "core_reference_cases.csv")).read().splitlines()
rows = [list(map(float, r.split(","))) for r in csv[1:]]
same = all(abs(r[5] - c["risk"]) == 0 and r[0] == c["age"] for r, c in zip(rows, cases))
report("Stata validation data", same and len(rows) == len(cases), f"{len(rows)} cases with R risks in tools/stata_validation for core_validate.do")

# ------------------------------------------------------------------ SAS (arithmetic only)
zs = zipfile.ZipFile(os.path.join(ROOT, "docs", "downloads", "CORE_SAS.zip"))
sas = zs.read("CORE_SAS/core_risk.sas").decode()
sblock = sas.split("then do;\n", 1)[1].split("\n    end;", 1)[0]
sparsed = []
for st in [x.strip() for x in sblock.split(";") if x.strip()]:
    m = re.fullmatch(r"(&?\w+)\s*=\s*(.+)", " ".join(st.split()))
    assert m, f"unexpected SAS statement: {st[:80]}"
    assert st.count("(") == st.count(")"), "unbalanced parentheses"
    expr = re.sub(r"&(\w+)", r"V['\1']", m.group(2))
    expr = re.sub(r"\b(_core_\w+)", r"V['\1']", expr)
    sparsed.append((m.group(1).lstrip("&"), compile(expr, "<sas>", "eval")))
senv = {"log": math.log, "exp": math.exp, "max": max}

def sas_risk(c, div):
    V = {"age": c["age"], "sex": c["sex"], "ast": c["AST"] * div, "alt": c["ALT"] * div,
         "ggt": c["GGT"] * div, "_core_div": div}
    for name, code in sparsed:
        V[name] = eval(code, senv, {"V": V})
    return V["gen"]

rel = max(abs(sas_risk(c, 1) - c["risk"]) / c["risk"] for c in cases)
report("SAS arithmetic (microkat/L)", rel < 1e-9, f"max relative error {rel:.2e} (formulas only; not run in SAS)")
rel = max(abs(sas_risk(c, 60) - c["risk"]) / c["risk"] for c in cases)
report("SAS arithmetic (ul=1)", rel < 1e-9, f"max relative error {rel:.2e}")

# ------------------------------------------------------------------ Excel (needs LibreOffice)
import shutil, subprocess, tempfile
sys.path.insert(0, os.path.join(ROOT, "tools"))
soffice = shutil.which("soffice") or shutil.which("libreoffice")
if soffice:
    import build_excel
    from openpyxl import load_workbook
    tmp = tempfile.mkdtemp()
    data_uk = [(c["age"], c["sex"], c["AST"], c["ALT"], c["GGT"]) for c in cases]
    data_ul = [(a, s_, x * 60, y * 60, z * 60) for a, s_, x, y, z in data_uk]
    build_excel.build(os.path.join(tmp, "uk.xlsx"), n_rows=len(cases), unit="\u00b5kat/L", data=data_uk)
    build_excel.build(os.path.join(tmp, "ul.xlsx"), n_rows=len(cases), unit="U/L", data=data_ul)
    shutil.copy(os.path.join(ROOT, "docs", "downloads", "core_model.xlsx"), os.path.join(tmp, "dl.xlsx"))
    subprocess.run([soffice, "--headless", "--calc", "--convert-to", "xlsx", "--outdir",
                    os.path.join(tmp, "out"), *(os.path.join(tmp, f) for f in ("uk.xlsx", "ul.xlsx", "dl.xlsx"))],
                   capture_output=True, timeout=600)
    for name, label in (("uk", "microkat/L"), ("ul", "U/L")):
        ws = load_workbook(os.path.join(tmp, "out", name + ".xlsx"), data_only=True, read_only=True)["Batch"]
        vals = [r[0] for r in ws.iter_rows(min_row=6, max_row=5 + len(cases), min_col=24, max_col=24, values_only=True)]
        good = all(isinstance(v, float) for v in vals)
        rel = max(abs(v - c["risk"]) / c["risk"] for v, c in zip(vals, cases)) if good else float("inf")
        report(f"Excel Batch sheet ({label})", good and rel < 1e-9,
               f"max relative error {rel:.2e} over {len(cases)} cases (recalculated in LibreOffice)")
    ws = load_workbook(os.path.join(tmp, "out", "dl.xlsx"), data_only=True)["Calculator"]
    report("Excel Calculator sheet", abs(ws["B12"].value - 0.06046892020188) < 1e-9,
           f"example patient gives {ws['B11'].value:.4f} (R: 0.0605)")
    shutil.rmtree(tmp, ignore_errors=True)
else:
    print("SKIP  Excel: LibreOffice (soffice) not found")

# ------------------------------------------------------------------ R copy
import subprocess
r = subprocess.run(["Rscript", os.path.join("tools", "check_r_copy.R")], cwd=ROOT, capture_output=True, text=True)
lines = [l for l in r.stdout.splitlines() if l]
report("R copy (core_model.R)", r.returncode == 0, "; ".join(lines[:-1]) or r.stderr.strip()[-300:])

print("\nALL PASS" if ok else "\nFAILURES")
sys.exit(0 if ok else 1)
