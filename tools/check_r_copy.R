# Checks docs/downloads/core_model.R against the original calculator/CORE_all.R.
# Run from the repository root:   Rscript tools/check_r_copy.R
suppressMessages(library(rms))
ok <- TRUE
check <- function(label, cond) {
  cat(sprintf("%s: %s\n", label, cond))
  ok <<- ok && isTRUE(cond)
}

orig <- new.env(); copy <- new.env()
owd <- setwd("calculator"); sys.source("CORE_all.R", envir = orig); setwd(owd)
suppressMessages(sys.source("docs/downloads/core_model.R", envir = copy))

# 1. Model function = original minus the start_age fallback
strip <- function(f) {
  f <- removeSource(f)
  b <- as.list(body(f))
  is_fallback <- vapply(b, function(e) any(grepl("start_age", deparse(e))), logical(1))
  body(f) <- as.call(b[!is_fallback])
  f
}
check("Model function identical to CORE_all.R apart from the start_age fallback",
      identical(deparse(strip(orig$PredictCORE_full)), deparse(removeSource(copy$PredictCORE_full))) &&
        !any(grepl("start_age", deparse(copy$PredictCORE_full))))

# 2. Predictions on the reference cases
ref <- read.csv("tools/stata_validation/core_reference_cases.csv")
d <- data.frame(age = ref$age, sex = factor(ref$sex, 0:1), GGT = ref$ggt, AST = ref$ast, ALT = ref$alt)
p_orig <- orig$PredictCORE_full(d)
check(sprintf("PredictCORE_full predictions identical on %d cases", nrow(d)),
      identical(p_orig, copy$PredictCORE_full(d)))
check("calculate_core(ul = FALSE) identical (microkat/L)",
      identical(p_orig, copy$calculate_core(ref, ul = FALSE)))
ul <- transform(ref, ast = ast * 60, alt = alt * 60, ggt = ggt * 60)
check("calculate_core(ul = TRUE) matches (U/L), max rel. diff < 1e-12",
      max(abs(copy$calculate_core(ul, ul = TRUE) - p_orig) / p_orig) < 1e-12)

# 3. Input handling
fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
x <- ref[1:5, ]
check("Errors on sex coded 1/2",        fails(copy$calculate_core(transform(x, sex = sex + 1))))
check("Errors on character sex",        fails(copy$calculate_core(transform(x, sex = as.character(sex)))))
check("Errors on non-positive enzyme",  fails(copy$calculate_core(transform(x, ast = -1))))
check("Errors on missing column",       fails(copy$calculate_core(x, ggt = "GGT_nope")))
xn <- x; xn$ast[2] <- NA; xn$sex[3] <- NA
pn <- copy$calculate_core(xn)
check("Missing inputs give NA, other rows unaffected",
      is.na(pn[2]) && is.na(pn[3]) && identical(pn[-(2:3)], p_orig[c(1, 4, 5)]))

# 4. The run section works on a loaded data frame named mydata
run <- new.env()
assign("mydata", data.frame(age = 58, sex = 1, ast = 54, alt = 72, ggt = 144), envir = run)
invisible(capture.output(sys.source("docs/downloads/core_model.R", envir = run)))
check("Run section adds core_risk = 0.0605 to mydata (U/L example)",
      abs(get("mydata", envir = run)$core_risk - 0.0604689202) < 1e-9)
check("No prediction-interval code in the download",
      !any(grepl("PredictionIntervals|PI\\(", readLines("docs/downloads/core_model.R"))))

cat(if (ok) "PASS\n" else "FAIL\n")
quit(status = if (ok) 0 else 1)
