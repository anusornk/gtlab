# Run:  Rscript tests/test_features.R   (from the GTLab folder)
for (f in c("R/gtheory.R", "R/helpers.R", "R/agreement.R")) source(f, encoding = "UTF-8")
ok <- function(cond, msg) { cat(if (isTRUE(cond)) "PASS" else "FAIL", "-", msg, "\n"); if (!isTRUE(cond)) quit(status = 1) }
rd <- function(d) { kv <- strsplit(readLines(file.path(d, "setup.txt"), warn = FALSE), "=", fixed = TRUE); setNames(lapply(kv, function(x) paste(x[-1], collapse = "=")), vapply(kv, `[`, "", 1)) }
runscript <- function(L) { f <- tempfile(fileext = ".R"); writeLines(L, f); capture.output(source(f, local = new.env(), encoding = "UTF-8")) }

## 1. The exported script reproduces the report byte for byte (raw data, fixed facet, means and options)
d <- "examples/10_Primer-style_PxIxO_O-fixed"; s <- rd(d)
fac <- .gt_parse_design_text(gsub("|", "\n", s$design, fixed = TRUE)); md <- gt_parse_measurement(s$meas, fac)
arr <- gt_read_scores(readLines(file.path(d, "data.txt")), fac); an <- gt_analyze(fac, arr = arr)
opt <- gsub("|", "\n", s$opt, fixed = TRUE); means <- lapply(strsplit(s$means, ",")[[1]], function(x) strsplit(trimws(x), "")[[1]])
ref <- gt_report("T", fac, md, an, TRUE, TRUE, NULL, opt, character(0), means)
out <- runscript(gt_script("T", fac, md, an, NULL, opt, character(0), means))
ok(identical(trimws(paste(out, collapse = "\n")), trimws(ref)), "exported script reproduces the report (crossed, O fixed)")

## 2. Nested design with Phi(lambda)
d <- "examples/01_Brennan4_Px(R-in-T)_T-fixed"; s <- rd(d)
fac <- .gt_parse_design_text(gsub("|", "\n", s$design, fixed = TRUE)); md <- gt_parse_measurement(s$meas, fac)
arr <- gt_read_scores(readLines(file.path(d, "data.txt")), fac); an <- gt_analyze(fac, arr = arr)
ref <- gt_report("N", fac, md, an, TRUE, TRUE, 4, "R=2", "T", list(c("P", "T")))
out <- runscript(gt_script("N", fac, md, an, 4, "R=2", "T", list(c("P", "T"))))
ok(identical(trimws(paste(out, collapse = "\n")), trimws(ref)), "exported script reproduces the report (nested, Phi(lambda), G-facets)")

## 3. Sums-of-squares route
fac <- gt_facets(c("Rows", "Cols"), c("R", "C"), c(4, 5), c(Inf, Inf)); an <- gt_analyze(fac, ss = c(R = 10, C = 16, RC = 30), df = c(3, 4, 12)); md <- gt_parse_measurement("R/C", fac)
out <- runscript(gt_script("SS", fac, md, an))
ok(any(grepl("0.250", out)) && any(grepl("0.225", out)), "exported script from sums of squares gives 0.250 / 0.225")

## 4. Unbalanced data round trip
set.seed(5); y <- outer(rnorm(20), rep(1, 6)) + matrix(rnorm(120), 20); y[c(3, 17, 40, 77)] <- NA
fac <- gt_facets(c("P", "I"), c("P", "I"), c(20, 6), c(Inf, Inf)); md <- gt_parse_measurement("P/I", fac); an <- gt_analyze(fac, arr = y)
ref <- gt_report("U", fac, md, an, TRUE, TRUE, NULL, "", character(0), list())
out <- runscript(gt_script("U", fac, md, an))
ok(identical(trimws(paste(out, collapse = "\n")), trimws(ref)), "exported script reproduces an unbalanced analysis (NA kept)")
ok(any(grepl("REML|Henderson", gt_warnings(an, fac, md))), "unbalanced warning is issued")

## 5. Warnings and automatic bootstrap facets
ok(identical(gt_default_ci_facets(fac, md), c("P", "I")), "all crossed random facets are resampled by default")
facn <- gt_facets(c("P", "T", "R"), c("P", "T", "R:T"), c(10, 3, 4), c(Inf, 3, Inf))
ok(is.null(gt_default_ci_facets(facn, gt_parse_measurement("P/TR", facn))), "nested or fixed facets: default falls back to persons only")
set.seed(1); z <- matrix(rnorm(200), 40); fz <- gt_facets(c("P", "I"), c("P", "I"), c(40, 5), c(Inf, Inf)); mz <- gt_parse_measurement("P/I", fz)
az <- gt_analyze(fz, arr = z)
ok(any(grepl("Negative variance", gt_warnings(az, fz, mz))), "negative variance estimate triggers a warning")
ok(any(grepl("only P", gt_warnings(az, fz, mz, list(facets = "P")) )) || any(grepl("resampled only", gt_warnings(az, fz, mz, list(facets = "P")))), "persons-only bootstrap triggers a warning")
# rater facet given explicitly (a facet named "Scorers B" would not be recognised by name)
fz <- gt_facets(c("Persons", "Items", "Sources"), c("P", "I", "S"), n = c(30, 5, 2), N = rep(Inf, 3))
set.seed(3); az <- array(rnorm(300), c(30, 5, 2)) + rnorm(30)
mz <- gt_parse_measurement("P/IS", fz)
ok(is.null(gt_agreement(az, fz, mz)) && !is.null(gt_agreement(az, fz, mz, rater = "S")), "agreement: rater facet chosen by argument")
# naming: public functions start with gt_; old names still work but warn
pub <- ls(globalenv())[vapply(ls(globalenv()), function(n) is.function(get(n)), TRUE)]
old <- c("agreement", "agreement_text", "read_scores", "read_ss", "read_wide_file", "wide_to_long", "build_report",
         "optimization_table", "plot_optimization", "interpret_results")
newfun <- setdiff(pub, c(old, "ok", "rd", "runscript", "%||%"))   # test helpers and the %||% operator
ok(all(grepl("^gt_", newfun)), sprintf("every public function is named gt_*: %s", paste(newfun[!grepl("^gt_", newfun)], collapse = ", ")))
w <- tryCatch(agreement(az, fz, mz, rater = "S"), warning = function(w) conditionMessage(w))
ok(is.character(w) && grepl("gt_agreement", w), "old name agreement() still works and points to gt_agreement()")
## Bootstrap: a crossed random rater facet with 2 levels can be resampled when named; the default skips it
set.seed(21); yb <- array(rnorm(30 * 8 * 2), c(30, 8, 2)) + rnorm(30)
fb <- gt_facets(c("P", "I", "R"), c("P", "I", "R"), c(30, 8, 2), rep(Inf, 3)); mb <- gt_parse_measurement("P/IR", fb)
eb <- function(a) { g <- gt_gstudy(gt_analyze(fb, arr = a), mb); c(g$coef_rel, g$coef_abs) }
cb <- gt_ci(eb, yb, fb, mb, B = 60, facets = c("P", "I", "R"))
ok(!is.null(cb) && identical(cb$facets, c("P", "I", "R")), "bootstrap resamples a named 2-level rater facet")
ok(!("R" %in% gt_default_ci_facets(fb, mb)), "default selection still skips facets with fewer than 5 levels")
ok(any(grepl("With 2 to 4 levels", gt_warnings(gt_analyze(fb, arr = yb), fb, mb, gt_ci(eb, yb, fb, mb, B = 60, facets = c("P", "I"))))), "warning suggests resampling the 2-level rater facet")
cat("\nAll feature tests passed.\n")
