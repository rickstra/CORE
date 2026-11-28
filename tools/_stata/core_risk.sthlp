{smcl}
{* *! version 1.0.0  27nov2026}{...}
{title:Title}

{phang}{bf:core_risk} {hline 2} CORE (Cirrhosis Outcome Risk Estimator) 10-year risk of major adverse liver outcomes

{title:Syntax}

{p 8 17 2}
{cmd:core_risk} {ifin}{cmd:,} {opt age(varname)} {opt sex(varname)} {opt ast(varname)} {opt alt(varname)} {opt ggt(varname)} {opth gen:erate(newvar)} [{opt ul} {opt replace}]

{title:Description}

{pstd}{cmd:core_risk} creates {it:newvar} holding the predicted 10-year risk (0 to 1) of
compensated or decompensated cirrhosis, hepatocellular carcinoma, liver transplant or
liver-related death, from the CORE model.

{title:Options}

{phang}{opt age()} age in years.{p_end}
{phang}{opt sex()} 1 = male, 0 = female.{p_end}
{phang}{opt ast()}, {opt alt()}, {opt ggt()} liver enzymes in microkat/L (default) or U/L with {opt ul}.{p_end}
{phang}{opt generate()} name of the new variable.{p_end}
{phang}{opt ul} enzymes are in U/L (1 microkat/L = 60 U/L).{p_end}
{phang}{opt replace} replace {it:newvar} if it exists.{p_end}

{title:Example}

{phang}{cmd:. core_risk, age(age) sex(male) ast(ast) alt(alt) ggt(ggt) generate(core) ul}{p_end}

{title:Reference}

{pstd}Strandberg R, et al. Use of new CORE risk score to predict 10 year risk of liver cirrhosis
in general population: population based cohort study. BMJ 2025. doi:10.1136/bmj-2024-083182{p_end}

{pstd}Web calculator: https://core-model.com{p_end}
