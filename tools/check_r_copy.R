# Checks docs/downloads/core_model.R against the original calculator/CORE_all.R.
# Run from the repository root:   Rscript tools/check_r_copy.R
suppressMessages(library(rms))
orig <- new.env(); copy <- new.env()
owd <- setwd("calculator"); sys.source("CORE_all.R", envir = orig); setwd(owd)
sys.source("docs/downloads/core_model.R", envir = copy)

same_fun <- identical(deparse(orig$PredictCORE_full), deparse(copy$PredictCORE_full))
ref <- read.csv(text = paste(readLines("tools/_stata/core_reference_cases.csv"), collapse = "\n"))
d <- data.frame(age = ref$age, sex = factor(ref$sex, 0:1), GGT = ref$ggt, AST = ref$ast, ALT = ref$alt)
p_orig <- orig$PredictCORE_full(d)
p_copy <- copy$PredictCORE_full(d)
cat(sprintf("Function body identical to CORE_all.R: %s\n", same_fun))
cat(sprintf("Predictions identical on %d cases: %s\n", nrow(d), identical(p_orig, p_copy)))
cat(sprintf("No prediction-interval code in copy: %s\n", !any(grepl("PredictionIntervals|PI\\(", readLines("docs/downloads/core_model.R")))))
ok <- same_fun && identical(p_orig, p_copy)
cat(if (ok) "PASS\n" else "FAIL\n")
quit(status = if (ok) 0 else 1)
