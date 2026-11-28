/* CORE example: one patient, enzymes in U/L */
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
