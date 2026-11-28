* CORE example: one patient, enzymes in U/L
clear
adopath + "`c(pwd)'"
input age sex ast alt ggt
58 1 54 72 144
end
core_risk, age(age) sex(sex) ast(ast) alt(alt) ggt(ggt) generate(core) ul
list
* Expected: core = .0605 (6.0%)
