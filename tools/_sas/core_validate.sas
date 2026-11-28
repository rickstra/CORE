/* Checks %core_risk against values computed with CORE_all.R in R.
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
