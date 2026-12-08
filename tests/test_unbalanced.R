# Run:  Rscript tests/test_unbalanced.R   (from the GTLab folder)
source("R/gtheory.R"); source("R/helpers.R"); source("R/agreement.R")
ok <- function(cond, msg) { cat(if (isTRUE(cond)) "PASS" else "FAIL", "-", msg, "\n"); if (!isTRUE(cond)) quit(status = 1) }
near <- function(a, b, tol = 1e-7) all(abs(a - b) < tol)
inf <- function(k) rep(Inf, k)

## A. On complete data Henderson 1 must reproduce the ANOVA estimates exactly
chk <- function(label, fac) {
  set.seed(7); y <- array(rnorm(prod(fac$n)), dim = fac$n)
  a <- gt_analyze(fac, arr = y); h <- gt_henderson(fac, y)
  ok(near(a$rand, h$rand), sprintf("balanced data: Henderson == ANOVA, %s", label))
}
chk("P x I", gt_facets(c("P", "I"), c("P", "I"), c(12, 6), inf(2)))
chk("P x I x O", gt_facets(c("P", "I", "O"), c("P", "I", "O"), c(8, 5, 3), inf(3)))
chk("P x (I:O)", gt_facets(c("P", "O", "I"), c("P", "O", "I:O"), c(8, 3, 4), inf(3)))
chk("(P:S) x I", gt_facets(c("S", "P", "I"), c("S", "P:S", "I"), c(4, 6, 5), inf(3)))

## B. Missing cells: unbiased recovery of known components (large simulated sample)
set.seed(11); np <- 400; ni <- 12; sp <- 1.0; si <- 0.5; se <- 0.8
y <- outer(rnorm(np, 0, sqrt(sp)), rep(1, ni)) + outer(rep(1, np), rnorm(ni, 0, sqrt(si))) + matrix(rnorm(np * ni, 0, sqrt(se)), np)
y[sample(length(y), 0.25 * length(y))] <- NA
fac <- gt_facets(c("Persons", "Items"), c("P", "I"), c(np, ni), inf(2))
an <- gt_analyze(fac, arr = y)
ok(isTRUE(an$unbalanced) && anyNA(y), "NA in the array routes to Henderson")
ok(abs(an$rand[["P"]] - sp) < 0.15, sprintf("25%% missing: sigma2(p) = %.3f (true %.2f)", an$rand[["P"]], sp))
ok(abs(an$rand[["PI"]] - se) < 0.10, sprintf("25%% missing: sigma2(pi,e) = %.3f (true %.2f)", an$rand[["PI"]], se))
gs <- gt_gstudy(an, gt_parse_measurement("P/I", fac))
ok(is.finite(gs$coef_rel) && gs$coef_rel > 0 && gs$coef_rel < 1, sprintf("G study runs on unbalanced data: Coef_G = %.3f", gs$coef_rel))
ok(an$fac$n[2] > 8 && an$fac$n[2] < 12, sprintf("effective number of items (harmonic mean) = %.2f", an$fac$n[2]))
ds <- gt_dstudy(an, gt_parse_measurement("P/I", fac), c(P = np, I = 20), c(Inf, Inf))
ok(is.list(ds) || is.data.frame(ds) || !is.null(ds), "D study runs on unbalanced data")

## C. Missing scores with a fixed facet are refused with a clear message
facf <- gt_facets(c("P", "I"), c("P", "I"), c(np, ni), c(Inf, ni))
r <- tryCatch(gt_analyze(facf, arr = y), error = function(e) conditionMessage(e))
ok(grepl("every facet is random", r), "fixed facet + missing scores -> clear error")

## D. Readers
fac3 <- gt_facets(c("P", "I"), c("P", "I"), c(3, 2), inf(2))
ok(is.na(read_scores(c("P,I,score", "1,1,5", "1,2,", "2,1,4", "2,2,3", "3,1,2", "3,2,6"), fac3, allow_missing = TRUE)[1, 2]), "long CSV with blank score read when allowed")
e <- tryCatch(read_scores(c("P,I,score", "1,1,5", "1,2,", "2,1,4", "2,2,3", "3,1,2", "3,2,6"), fac3), error = function(e) "err")
ok(identical(e, "err"), "blank score refused by default")
ok(is.na(read_scores("NA 3 4 5 1 2", fac3, allow_missing = TRUE)[1, 1]), "vector with NA read when allowed")
## E. Multi-facet bootstrap
set.seed(3); yy <- outer(rnorm(30), rep(1, 8)) + matrix(rnorm(240), 30)
f2 <- gt_facets(c("P", "I"), c("P", "I"), c(30, 8), c(Inf, Inf)); m2 <- gt_parse_measurement("P/I", f2)
fn2 <- function(a) { g <- gt_gstudy(gt_analyze(f2, arr = a), m2); c(g$coef_rel, g$coef_abs) }
c1 <- gt_ci(fn2, yy, f2, m2, B = 100); c2 <- gt_ci(fn2, yy, f2, m2, B = 100, facets = c("P", "I"))
ok(identical(c1$facets, "P") && identical(c2$facets, c("P", "I")), "gt_ci reports which facets were resampled")
ok(all(c2$q[1, ] < c2$q[2, ]) && all(c2$q > 0 & c2$q < 1), "multi-facet interval is ordered and within (0,1)")
yy[sample(length(yy), 30)] <- NA
c3 <- gt_ci(fn2, yy, f2, m2, B = 100, facets = c("P", "I"))
ok(!is.null(c3), "bootstrap works with missing scores (Henderson inside the loop)")
cat("\nAll unbalanced tests passed.\n")
