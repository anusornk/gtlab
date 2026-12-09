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
ok(an$fac$n[2] == 12 && an$n_eff[2] > 8 && an$n_eff[2] < 12, sprintf("coefficients use the planned 12 items; harmonic-mean number observed = %.2f", an$n_eff[2]))
go <- gt_gstudy(an, gt_parse_measurement("P/I", fac), n_basis = "observed")
ok(go$coef_rel < gs$coef_rel, sprintf("observed-score coefficient (harmonic-mean n) %.3f < planned %.3f", go$coef_rel, gs$coef_rel))
ds <- gt_dstudy(an, gt_parse_measurement("P/I", fac), c(P = np, I = 20), c(Inf, Inf))
ok(is.list(ds) || is.data.frame(ds) || !is.null(ds), "D study runs on unbalanced data")

## C. Missing scores with a fixed facet are refused with a clear message
facf <- gt_facets(c("P", "I"), c("P", "I"), c(np, ni), c(Inf, ni))
r <- tryCatch(gt_analyze(facf, arr = y), error = function(e) conditionMessage(e))
ok(grepl("every facet is random", r), "fixed facet + missing scores -> clear error")

## D. Readers
fac3 <- gt_facets(c("P", "I"), c("P", "I"), c(3, 2), inf(2))
ok(is.na(gt_read_scores(c("P,I,score", "1,1,5", "1,2,", "2,1,4", "2,2,3", "3,1,2", "3,2,6"), fac3, allow_missing = TRUE)[1, 2]), "long CSV with blank score read when allowed")
e <- tryCatch(gt_read_scores(c("P,I,score", "1,1,5", "1,2,", "2,1,4", "2,2,3", "3,1,2", "3,2,6"), fac3), error = function(e) "err")
ok(identical(e, "err"), "blank score refused by default")
ok(is.na(gt_read_scores("NA 3 4 5 1 2", fac3, allow_missing = TRUE)[1, 1]), "vector with NA read when allowed")
## E. Multi-facet bootstrap
set.seed(3); yy <- outer(rnorm(30), rep(1, 8)) + matrix(rnorm(240), 30)
f2 <- gt_facets(c("P", "I"), c("P", "I"), c(30, 8), c(Inf, Inf)); m2 <- gt_parse_measurement("P/I", f2)
fn2 <- function(a) { g <- gt_gstudy(gt_analyze(f2, arr = a), m2); c(g$coef_rel, g$coef_abs) }
c1 <- gt_ci(fn2, yy, f2, m2, B = 100); c2 <- gt_ci(fn2, yy, f2, m2, B = 100, facets = c("P", "I"))
ok(identical(c1$facets, "P") && identical(c2$facets, c("P", "I")), "gt_ci reports which facets were resampled")
ok(all(c2$q[1, ] < c2$q[2, ]) && all(c2$q > 0 & c2$q < 1), "multi-facet interval is ordered and within (0,1)")
yy[sample(length(yy), 30)] <- NA
c3 <- gt_ci(fn2, yy, f2, m2, B = 100, facets = c("P", "I"))
ok(!is.null(c3), "bootstrap works with missing scores (estimator inside the loop)")
## F. REML
simarr <- function(fac, sd) {   # every component clearly positive
  arr <- array(0, fac$n); srcs <- .gt_sources(fac)
  for (k in seq_along(srcs)) { K <- match(srcs[[k]]$K, fac$letter); e <- array(rnorm(prod(fac$n[K]), 0, sd), fac$n[K])
    idx <- as.matrix(expand.grid(lapply(fac$n, seq_len))); arr[idx] <- arr[idx] + e[idx[, K, drop = FALSE]] }
  arr }
for (fx in list(list("P x I", gt_facets(c("P", "I"), c("P", "I"), c(30, 8), inf(2))),
                list("P x I x O", gt_facets(c("P", "I", "O"), c("P", "I", "O"), c(15, 5, 4), inf(3))),
                list("P x (I:O)", gt_facets(c("P", "O", "I"), c("P", "O", "I:O"), c(15, 4, 4), inf(3))))) {
  set.seed(21); y <- simarr(fx[[2]], 1); a <- gt_analyze(fx[[2]], arr = y)
  if (all(a$rand > 0)) ok(max(abs(gt_reml(fx[[2]], y)$rand - a$rand)) < 1e-5, sprintf("balanced data, positive estimates: REML == ANOVA, %s", fx[[1]]))
}
set.seed(4); y <- outer(rnorm(40), rep(1, 8)) + outer(rep(1, 40), rnorm(8, 0, .7)) + matrix(rnorm(320, 0, 1.1), 40); y[sample(320, 70)] <- NA
f8 <- gt_facets(c("P", "I"), c("P", "I"), c(40, 8), inf(2))
r <- gt_analyze(f8, arr = y); h <- gt_analyze(f8, arr = y, missing = "henderson")
ok(identical(r$method, "REML") && identical(h$method, "Henderson 1"), "REML is the default for missing scores; Henderson on request")
ok(isTRUE(r$reml$converged) && all(r$rand >= 0) && all(is.finite(r$se)), "REML converges, estimates >= 0, standard errors available")
src <- readLines("validation/simulation_extended.R"); i <- grep("reml <- function", src); j <- grep("exp\\(o\\$par\\) }", src)
np <- 40; ni <- 8; eval(parse(text = src[i:j])); ref <- reml(y, pmax(h$rand, .1))
ok(max(abs(ref - r$rand)) < 1e-3, sprintf("REML agrees with direct likelihood maximisation (max diff %.1e)", max(abs(ref - r$rand))))
## G. REML robustness
ll_dense <- function(fac, arr) { ok <- !is.na(arr); obs <- which(ok, arr.ind = TRUE); y <- arr[ok]; N <- length(y); srcs <- .gt_sources(fac)
  Ks <- lapply(srcs, function(s) { f <- interaction(as.data.frame(obs[, match(s$K, fac$letter), drop = FALSE]), drop = TRUE); tcrossprod(model.matrix(~ f - 1)) })
  function(th) { V <- Reduce(`+`, Map(`*`, th, Ks)); ch <- chol(V); Vi <- chol2inv(ch); s1 <- sum(Vi); r <- y - sum(Vi %*% y) / s1; -sum(log(diag(ch))) - .5 * log(s1) - .5 * sum(r * (Vi %*% r)) } }
if (file.exists("tests/reml_sparse_case.rds")) {
  x <- readRDS("tests/reml_sparse_case.rds"); r <- gt_reml(x$fac, x$arr); f <- ll_dense(x$fac, x$arr)
  ok(abs(f(r$rand) - (-11.74386)) < 1e-3 && !is.null(r$note), "very sparse 9x3x3 data (29 scores): maximum reached and a warning is issued")
}
set.seed(8); y <- array(rnorm(240), c(20, 6, 2)); y[sample(240, 60)] <- NA          # pure noise: true components 0
f3 <- gt_facets(c("P", "I", "O"), c("P", "I", "O"), c(20, 6, 2), inf(3)); r <- gt_reml(f3, y); f <- ll_dense(f3, y)
best <- max(sapply(1:3, function(k) -optim(sqrt(r$rand) + runif(7, 0, .3) * (k > 1), function(p) -tryCatch(f(pmax(p^2, c(rep(0, 6), 1e-6))), error = function(e) -1e10), control = list(maxit = 3000))$value))
ok(best - f(r$rand) < 1e-6 && all(r$rand >= 0), "pure-noise data: REML at the maximum with estimates >= 0")
set.seed(9); y <- matrix(rnorm(400), 40) + rnorm(40); y[1, ] <- NA; y[, 3] <- NA                     # a person and an item with no scores
r <- gt_analyze(gt_facets(c("P", "I"), c("P", "I"), c(40, 10), inf(2)), arr = y)
ok(identical(r$method, "REML") && all(is.finite(r$rand)), "a person and an item with no scores at all")
## Sparse rater assignment (2 of 8 raters per person): both coefficients reported, the collected-score ones first
source("R/interpret.R")
set.seed(11); np <- 96; y <- outer(rnorm(np), rep(1, 8)) + matrix(rnorm(np * 8), np)
for (i in 1:np) y[i, -sample(8, 2)] <- NA
fs <- gt_facets(c("Persons", "Raters"), c("P", "R"), c(np, 8), inf(2)); ms <- gt_parse_measurement("P/R", fs)
as <- gt_analyze(fs, arr = y); oc <- .gt_observed_coefs(as, ms)
ok(isTRUE(oc$sparse) && abs(oc$ratio[["R"]] - 0.25) < 1e-9, "sparse design detected (2.00 of 8 raters per person)")
ok(oc$gs$coef_rel < gt_gstudy(as, ms)$coef_rel, "collected-score coefficient below the declared-design coefficient")
ap <- gt_apa_results(fs, ms, as, gt_gstudy(as, ms))
ok(grepl("reliability is reported for the scores collected", ap) && grepl("no one received", ap), "APA paragraph leads with the collected-score coefficients")
ok(any(grepl("which no one received", gt_warnings(as, fs, ms))), "warning names the collected-score coefficients")
fm <- gt_facets(c("Persons", "Items", "Occasions"), c("P", "I", "O"), c(20, 6, 2), inf(3)); mm <- gt_parse_measurement("P/IO", fm)
set.seed(12); ym <- array(rnorm(240), c(20, 6, 2)) + rnorm(20); ym[sample(240, 24)] <- NA
am <- gt_analyze(fm, arr = ym); ocm <- .gt_observed_coefs(am, mm)
ok(!isTRUE(ocm$sparse) && grepl("for the incomplete scores collected", gt_apa_results(fm, mm, am, gt_gstudy(am, mm))), "10% random deletion: not sparse, both coefficients in the paragraph")
cat("\nAll unbalanced tests passed.\n")
