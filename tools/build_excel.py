"""Build the Excel version of CORE: docs/downloads/core_model.xlsx

Run from the repository root:   python3 tools/build_excel.py
Validated by tools/check_downloads.py (recalculates a copy with LibreOffice).

Sheets
  Calculator  one patient, with out-of-range warnings
  Batch       up to N patients, one per row
  Model       knots and coefficients from calculator/CORE_all.R
All results are live Excel formulas (LN, EXP, MAX, IF, AND, OR, ISNUMBER only).
"""
import os, re, sys
from openpyxl import Workbook
from openpyxl.comments import Comment
from openpyxl.styles import Alignment, Border, Font, PatternFill, Side
from openpyxl.worksheet.datavalidation import DataValidation

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(ROOT, "tools"))

KNOTS = [("age", (30.65, 39.27, 46.68, 56.16, 70.52), False),
         ("GGT", (0.14, 0.25, 0.39, 1.18, 5.0), True),
         ("AST", (0.21, 0.30, 0.37, 0.63, 1.81), True),
         ("ALT", (0.15, 0.28, 0.43, 1.01, 2.66), True)]
NAMES = ["Intercept", "sex",
         "age", "age'", "age''", "age'''",
         "age x sex", "age' x sex", "age'' x sex", "age''' x sex",
         "GGT", "GGT'", "GGT''", "GGT'''",
         "AST", "AST'", "AST''", "AST'''",
         "ALT", "ALT'", "ALT''", "ALT'''",
         "GGT x sex", "GGT' x sex", "GGT'' x sex", "GGT''' x sex",
         "AST x sex", "AST' x sex", "AST'' x sex", "AST''' x sex",
         "ALT x sex", "ALT' x sex", "ALT'' x sex", "ALT''' x sex",
         "GGT x age", "GGT x age'", "GGT x age''", "GGT x age'''", "GGT' x age", "GGT'' x age", "GGT''' x age",
         "GGT x AST", "GGT x AST'", "GGT x AST''", "GGT x AST'''", "GGT' x AST", "GGT'' x AST", "GGT''' x AST",
         "GGT x ALT", "GGT x ALT'", "GGT x ALT''", "GGT x ALT'''", "GGT' x ALT", "GGT'' x ALT", "GGT''' x ALT",
         "AST x ALT", "AST x ALT'", "AST x ALT''", "AST x ALT'''", "AST' x ALT", "AST'' x ALT", "AST''' x ALT"]

def read_beta():
    src = open(os.path.join(ROOT, "calculator", "CORE_all.R"), encoding="utf-8").read()
    body = src.split("beta <- c(")[1].split(")")[0]
    return [float(v) for v in re.findall(r"=\s*(-?\d+\.\d+)", body)]

ARIAL = "Arial"
PLUM = "4F0433"
F_TITLE = Font(name=ARIAL, size=16, bold=True, color=PLUM)
F_H = Font(name=ARIAL, size=11, bold=True, color="FFFFFF")
F_B = Font(name=ARIAL, size=10)
F_BOLD = Font(name=ARIAL, size=10, bold=True)
F_NOTE = Font(name=ARIAL, size=9, italic=True, color="666666")
F_IN = Font(name=ARIAL, size=11, color="0000FF")
F_LINK = Font(name=ARIAL, size=10, color="008000")
F_RES = Font(name=ARIAL, size=20, bold=True, color=PLUM)
FILL_H = PatternFill("solid", fgColor=PLUM)
FILL_IN = PatternFill("solid", fgColor="FFFF00")
FILL_RES = PatternFill("solid", fgColor="FEEEEB")
FILL_WORK = PatternFill("solid", fgColor="F1F1F1")
THIN = Side(style="thin", color="BBBBBB")
BOX = Border(left=THIN, right=THIN, top=THIN, bottom=THIN)

# Column layout of a computation row (Calculator working row and Batch rows)
# A age | B sex | C AST | D ALT | E GGT | F valid | G-J age basis | K-N lnGGT basis
# O-R lnAST basis | S-V lnALT basis | W linear predictor | X risk
BASIS = {"age": "GHIJ", "GGT": "KLMN", "AST": "OPQR", "ALT": "STUV"}
SRC = {"GGT": "E", "AST": "C", "ALT": "D"}


def model_sheet(wb, beta):
    ws = wb.create_sheet("Model")
    ws["A1"] = "CORE model parameters"; ws["A1"].font = F_TITLE
    ws["A2"] = ("Copied from PredictCORE_full() in calculator/CORE_all.R "
                "(https://github.com/rickstra/CORE). Do not edit.")
    ws["A2"].font = F_NOTE
    ws["A4"] = "Knots"; ws["A4"].font = F_BOLD
    hdr = ["Variable", "Scale", "Knot 1", "Knot 2", "Knot 3", "Knot 4", "Knot 5"]
    for j, h in enumerate(hdr):
        c = ws.cell(row=5, column=1 + j, value=h); c.font = F_H; c.fill = FILL_H
    knot_rows = {}
    r = 6
    for name, kn, logged in KNOTS:
        ws.cell(row=r, column=1, value=name).font = F_B
        ws.cell(row=r, column=2, value="years" if name == "age" else "microkat/L").font = F_B
        for j, v in enumerate(kn):
            c = ws.cell(row=r, column=3 + j, value=v); c.font = F_IN
        knot_rows[name] = r
        r += 1
    # Spline knots on the model scale (log for enzymes)
    ws.cell(row=r + 1, column=1, value="Knots on the model scale (log for enzymes)").font = F_BOLD
    for j, h in enumerate(hdr[:1] + ["Transform"] + hdr[2:]):
        c = ws.cell(row=r + 2, column=1 + j, value=h); c.font = F_H; c.fill = FILL_H
    t_rows = {}
    rr = r + 3
    for name, kn, logged in KNOTS:
        ws.cell(row=rr, column=1, value=name).font = F_B
        ws.cell(row=rr, column=2, value="ln" if logged else "none").font = F_B
        for j in range(5):
            col = "CDEFG"[j]
            src = f"{col}{knot_rows[name]}"
            c = ws.cell(row=rr, column=3 + j, value=f"=LN({src})" if logged else f"={src}")
            c.font = F_B; c.number_format = "0.000000"
        t_rows[name] = rr
        rr += 1
    # Coefficients
    rc = rr + 1
    ws.cell(row=rc, column=1, value="Coefficients (logistic model)").font = F_BOLD
    for j, h in enumerate(["#", "Term", "Coefficient"]):
        c = ws.cell(row=rc + 1, column=1 + j, value=h); c.font = F_H; c.fill = FILL_H
    coef_cells = []
    for i, (n, b) in enumerate(zip(NAMES, beta)):
        row = rc + 2 + i
        ws.cell(row=row, column=1, value=i + 1).font = F_B
        ws.cell(row=row, column=2, value=n).font = F_B
        c = ws.cell(row=row, column=3, value=b); c.font = F_IN; c.number_format = "0.00000000"
        coef_cells.append(f"Model!$C${row}")
    ws.cell(row=rc + 2 + len(beta) + 1, column=1,
            value="Spline terms (') are restricted cubic spline bases as in rms::rcs; "
                  "'x' denotes a product term as in rms %ia%.").font = F_NOTE
    ws.column_dimensions["A"].width = 12
    ws.column_dimensions["B"].width = 16
    for col in "CDEFG":
        ws.column_dimensions[col].width = 14
    return t_rows, coef_cells


def row_formulas(r, t_rows, coef, div_ref):
    """Formulas for columns F..X of computation row r."""
    f = {}
    f["F"] = (f"=AND(ISNUMBER(A{r}),ISNUMBER(C{r}),ISNUMBER(D{r}),ISNUMBER(E{r}),"
              f"OR(B{r}=0,B{r}=1),A{r}>0,C{r}>0,D{r}>0,E{r}>0,ISNUMBER(B{r}))")
    for var, cols in BASIS.items():
        tr = t_rows[var]
        k = [f"Model!${c}${tr}" for c in "CDEFG"]
        x0 = cols[0]
        f[x0] = (f"=IF($F{r},A{r},\"\")" if var == "age"
                 else f"=IF($F{r},LN({SRC[var]}{r}/{div_ref}),\"\")")
        x = f"{x0}{r}"
        for j in range(3):
            num = (f"MAX({x}-{k[j]},0)^3"
                   f"-MAX({x}-{k[3]},0)^3*({k[4]}-{k[j]})/({k[4]}-{k[3]})"
                   f"+MAX({x}-{k[4]},0)^3*({k[3]}-{k[j]})/({k[4]}-{k[3]})")
            f[cols[1 + j]] = f"=IF($F{r},({num})/({k[4]}-{k[0]})^2,\"\")"
    A = [f"{c}{r}" for c in BASIS["age"]]
    G = [f"{c}{r}" for c in BASIS["GGT"]]
    S = [f"{c}{r}" for c in BASIS["AST"]]
    L = [f"{c}{r}" for c in BASIS["ALT"]]
    sx = f"B{r}"
    ia = lambda a, b: [f"{a[0]}*{b[0]}"] + [f"{a[0]}*{v}" for v in b[1:]] + [f"{v}*{b[0]}" for v in a[1:]]
    terms = ([sx] + A + [f"{v}*{sx}" for v in A] + G + S + L
             + [f"{v}*{sx}" for v in G] + [f"{v}*{sx}" for v in S] + [f"{v}*{sx}" for v in L]
             + ia(G, A) + ia(G, S) + ia(G, L) + ia(S, L))
    assert len(terms) == 61
    lp = coef[0] + "".join(f"+{c}*{t}" for c, t in zip(coef[1:], terms))
    f["W"] = f"=IF($F{r},{lp},\"\")"
    f["X"] = f"=IF($F{r},1/(1+EXP(-W{r})),\"\")"
    assert len(f["W"]) < 8000
    return f


WORK_HEAD = ["Age", "Sex (1/0)", "AST", "ALT", "GGT", "Valid input",
             "age", "age'", "age''", "age'''", "ln GGT", "GGT'", "GGT''", "GGT'''",
             "ln AST", "AST'", "AST''", "AST'''", "ln ALT", "ALT'", "ALT''", "ALT'''",
             "Linear predictor", "Risk"]


def calculator_sheet(wb, t_rows, coef):
    ws = wb.active; ws.title = "Calculator"
    ws.sheet_view.showGridLines = False
    ws["A1"] = "CORE – Cirrhosis Outcome Risk Estimator"; ws["A1"].font = F_TITLE
    ws["A2"] = "10-year risk of major adverse liver outcomes. Edit the yellow cells."; ws["A2"].font = F_NOTE
    labels = [("Age (years)", 58), ("Sex", "Male"), ("Unit for liver tests", "U/L"),
              ("AST", 54), ("ALT", 72), ("GGT", 144)]
    for i, (lab, val) in enumerate(labels):
        r = 4 + i
        ws.cell(row=r, column=1, value=lab).font = F_BOLD
        c = ws.cell(row=r, column=2, value=val); c.font = F_IN; c.fill = FILL_IN; c.border = BOX
        c.alignment = Alignment(horizontal="right")
    for r in (7, 8, 9):
        ws.cell(row=r, column=3, value="=$B$6").font = F_B
    ws["C4"] = "Example values shown (expected result 6.0%)"; ws["C4"].font = F_NOTE
    dv_sex = DataValidation(type="list", formula1='"Male,Female"', allow_blank=True)
    dv_unit = DataValidation(type="list", formula1='"U/L,µkat/L"', allow_blank=False)
    ws.add_data_validation(dv_sex); ws.add_data_validation(dv_unit)
    dv_sex.add("B5"); dv_unit.add("B6")
    ws["B6"].comment = Comment("U/L or µkat/L. 1 µkat/L = 60 U/L.", "CORE")

    ws["A11"] = "Estimated 10-year risk"; ws["A11"].font = F_BOLD
    ws["B11"] = ('=IF(X32="","Enter all values",IF(X32>0.2,">20%",IF(X32<0.001,"<0.1%",X32)))')
    ws["B11"].font = F_RES; ws["B11"].fill = FILL_RES; ws["B11"].number_format = "0.0%"
    ws["B11"].alignment = Alignment(horizontal="right")
    ws["A12"] = "Unrounded risk"; ws["A12"].font = F_B
    ws["B12"] = "=X32"; ws["B12"].font = F_B; ws["B12"].number_format = "0.0000%"

    ws["A14"] = "Warnings"; ws["A14"].font = F_BOLD
    warn = [
        '=IF(AND($F$32,B4<20),"Age is very low. The estimate may be unreliable below 20 years.","")',
        '=IF(AND($F$32,B4>80),"Age is very high. The estimate may be unreliable above 80 years.","")',
        '=IF(AND($F$32,E32>25*IF($B$6="U/L",60,1)),"GGT is very high. The estimate may be unreliable above "&25*IF($B$6="U/L",60,1)&" "&$B$6&".","")',
        '=IF(AND($F$32,C32>12*IF($B$6="U/L",60,1)),"AST is very high. The estimate may be unreliable above "&12*IF($B$6="U/L",60,1)&" "&$B$6&".","")',
        '=IF(AND($F$32,D32>20*IF($B$6="U/L",60,1)),"ALT is very high. The estimate may be unreliable above "&20*IF($B$6="U/L",60,1)&" "&$B$6&".","")',
        '=IF(OR(B4="",B5="",B7="",B8="",B9=""),"",IF($F$32,"","Check inputs: age and liver tests must be positive numbers and sex Male or Female."))',
    ]
    for i, w in enumerate(warn):
        c = ws.cell(row=15 + i, column=1, value=w); c.font = Font(name=ARIAL, size=10, color="B84145")

    ws["A22"] = ("Reference: Strandberg R, et al. Use of new CORE risk score to predict 10 year risk of liver "
                 "cirrhosis in general population: population based cohort study. BMJ 2025. "
                 "doi:10.1136/bmj-2024-083182")
    ws["A22"].font = F_NOTE
    ws["A23"] = "Web calculator: https://core-model.com"; ws["A23"].font = F_NOTE

    ws["A30"] = "Working (calculated from the inputs above; do not edit)"; ws["A30"].font = F_BOLD
    for j, h in enumerate(WORK_HEAD):
        c = ws.cell(row=31, column=1 + j, value=h); c.font = F_H; c.fill = FILL_H
    ws["A32"] = '=IF(ISNUMBER(B4),B4,"")'
    ws["B32"] = '=IF(B5="Male",1,IF(B5="Female",0,""))'
    ws["C32"] = '=IF(ISNUMBER(B7),B7,"")'
    ws["D32"] = '=IF(ISNUMBER(B8),B8,"")'
    ws["E32"] = '=IF(ISNUMBER(B9),B9,"")'
    for col, fml in row_formulas(32, t_rows, coef, 'IF($B$6="U/L",60,1)').items():
        ws[f"{col}32"] = fml
    for j in range(24):
        c = ws.cell(row=32, column=1 + j); c.font = F_B; c.fill = FILL_WORK
        c.number_format = "0.000000"
    ws["X32"].number_format = "0.0000%"
    ws["F32"].number_format = "General"
    for j in range(4, 25):
        ws.column_dimensions[ws.cell(row=1, column=j).column_letter].width = 13
    ws.column_dimensions["A"].width = 26
    ws.column_dimensions["B"].width = 18
    ws.column_dimensions["C"].width = 12
    for r in range(30, 33):
        ws.row_dimensions[r].outlineLevel = 1
    ws.sheet_properties.outlinePr.summaryBelow = False


def batch_sheet(wb, t_rows, coef, n_rows, unit="U/L", data=None):
    ws = wb.create_sheet("Batch")
    ws["A1"] = "CORE – many patients"; ws["A1"].font = F_TITLE
    ws["A2"] = ("Paste one patient per row from row 6 (yellow columns A–E). Sex: 1 = male, 0 = female. "
                "The risk appears in the Risk column. Row 6 holds an example; overwrite or delete it.")
    ws["A2"].font = F_NOTE
    ws["A3"] = "Unit for liver tests"; ws["A3"].font = F_BOLD
    ws["C3"] = unit; ws["C3"].font = F_IN; ws["C3"].fill = FILL_IN; ws["C3"].border = BOX
    dv = DataValidation(type="list", formula1='"U/L,µkat/L"', allow_blank=False)
    ws.add_data_validation(dv); dv.add("C3")
    ws["D3"] = "1 µkat/L = 60 U/L"; ws["D3"].font = F_NOTE
    # Visible columns: A-E inputs, then G = risk (link to X)
    head = ["Age", "Sex (1/0)", "AST", "ALT", "GGT"]
    for j, h in enumerate(head):
        c = ws.cell(row=5, column=1 + j, value=h); c.font = F_H; c.fill = FILL_H
    for j, h in enumerate(WORK_HEAD[5:], start=6):
        c = ws.cell(row=5, column=j, value=h); c.font = F_H; c.fill = FILL_H
    ws.cell(row=5, column=25, value="Risk (%)").font = F_H
    ws.cell(row=5, column=25).fill = FILL_H
    rows = data if data is not None else [(58, 1, 54, 72, 144)]
    for i in range(n_rows):
        r = 6 + i
        if i < len(rows):
            for j, v in enumerate(rows[i]):
                ws.cell(row=r, column=1 + j, value=v)
        for j in range(5):
            c = ws.cell(row=r, column=1 + j); c.font = F_IN; c.fill = FILL_IN
        for col, fml in row_formulas(r, t_rows, coef, 'IF($C$3="U/L",60,1)').items():
            ws[f"{col}{r}"] = fml
        ws[f"F{r}"].number_format = "General"
        ws[f"Y{r}"] = f"=X{r}"
        ws[f"Y{r}"].number_format = "0.0%"
        ws[f"Y{r}"].font = F_BOLD
        if data is None:
            for col in "FGHIJKLMNOPQRSTUVWX":
                ws[f"{col}{r}"].font = F_B
    # Hide working columns F-X so users see inputs and the result side by side
    for col in "FGHIJKLMNOPQRSTUVWX":
        ws.column_dimensions[col].hidden = True
        ws.column_dimensions[col].outlineLevel = 1
    ws.column_dimensions["Y"].width = 12
    ws.freeze_panes = "A6"
    for col in "ABCDE":
        ws.column_dimensions[col].width = 11


def readme_sheet(wb, n_rows):
    ws = wb.create_sheet("About")
    lines = [
        ("CORE – Cirrhosis Outcome Risk Estimator (Excel)", F_TITLE),
        ("Predicted 10-year risk of compensated or decompensated cirrhosis, hepatocellular carcinoma, "
         "liver transplant or liver-related death.", F_B),
        ("", F_B),
        ("Calculator: one patient. Edit the yellow cells; the risk and any warnings update automatically.", F_B),
        (f"Batch: up to {n_rows} patients, one per row. Choose the unit in cell C3.", F_B),
        ("Model: knots and coefficients, copied from calculator/CORE_all.R. Do not edit.", F_B),
        ("", F_B),
        ("Inputs: age in years; sex 1 = male, 0 = female; AST, ALT and GGT in U/L or µkat/L "
         "(1 µkat/L = 60 U/L).", F_B),
        ("Estimates may be unreliable for ages outside 20–80 years or very high enzyme levels. "
         "Not validated for people with known liver disease.", F_B),
        ("Prediction intervals are not included; see the web calculator.", F_B),
        ("", F_B),
        ("Checked against the R implementation (CORE_all.R) on 10,000 test cases.", F_B),
        ("Strandberg R, et al. BMJ 2025. doi:10.1136/bmj-2024-083182", F_NOTE),
        ("https://core-model.com  |  https://github.com/rickstra/CORE", F_NOTE),
    ]
    for i, (t, f) in enumerate(lines):
        c = ws.cell(row=1 + i, column=1, value=t); c.font = f
    ws.column_dimensions["A"].width = 120


def build(path, n_rows=1000, unit="U/L", data=None):
    beta = read_beta()
    assert len(beta) == 62
    wb = Workbook()
    calc = wb.active
    t_rows, coef = model_sheet(wb, beta)
    calculator_sheet(wb, t_rows, coef)
    batch_sheet(wb, t_rows, coef, n_rows, unit, data)
    readme_sheet(wb, n_rows)
    wb._sheets = [wb["Calculator"], wb["Batch"], wb["Model"], wb["About"]]
    wb.active = 0
    wb.calculation.fullCalcOnLoad = True   # Excel recalculates everything when opened
    wb.save(path)


if __name__ == "__main__":
    out = os.path.join(ROOT, "docs", "downloads", "core_model.xlsx")
    build(out)
    print("Wrote", out)
