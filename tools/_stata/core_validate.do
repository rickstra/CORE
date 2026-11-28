* Checks core_risk against values computed with CORE_all.R in R.
* Run from the folder containing core_risk.ado and core_reference_cases.csv.
clear all
adopath + "`c(pwd)'"
import delimited using core_reference_cases.csv, clear asdouble
core_risk, age(age) sex(sex) ast(ast) alt(alt) ggt(ggt) generate(risk_stata)
gen double reldiff = abs(risk_stata - risk_r) / risk_r
summarize reldiff
assert reldiff < 1e-9
di as result "PASS: core_risk matches R for all " _N " reference cases"

* Same cases in U/L
replace ast = ast * 60
replace alt = alt * 60
replace ggt = ggt * 60
core_risk, age(age) sex(sex) ast(ast) alt(alt) ggt(ggt) generate(risk_ul) ul
assert abs(risk_ul - risk_r) / risk_r < 1e-9
di as result "PASS: U/L option"
