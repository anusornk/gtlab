# GTLab 0.4.0: coverage of 95% intervals when the rater facet has few levels (reviewer request, BRM).
# Usage from the GTLab folder:
#   Rscript validation/simulation_raters.R <n_raters> <s2_pr> <s2_r> <R> <B> [n_persons] [n_items]
# Design: persons x items x raters, all random. Components other than s2_pr and s2_r are fixed:
#   s2_p = 1, s2_i = 0.4, s2_pi = 0.3, s2_ir = 0.1, s2_pir,e = 1.
# Intervals compared (all percentile, B resamples):
#   PI   - GTLab default: persons and items resampled, raters not resampled (gt_default_ci_facets)
#   PIR  - persons, items and raters resampled independently (raters resampled despite few levels)
#   PAR  - parametric bootstrap: data simulated from the estimated components (negative set to 0),
#          components re-estimated, coefficients recomputed
# Output: validation/simR_<nr>_<spr>_<sr>_<np>_<ni>_B<B>.csv ; progress to stdout every 25 data sets.
source("R/gtheory.R"); source("R/agreement.R"); source("R/helpers.R")
a <- commandArgs(TRUE)
nr <- as.integer(a[1]); spr <- as.numeric(a[2]); sr <- as.numeric(a[3]); R <- as.integer(a[4]); B <- as.integer(a[5])
np <- if (length(a) >= 6) as.integer(a[6]) else 50L; ni <- if (length(a) >= 7) as.integer(a[7]) else 10L
s <- c(p = 1, i = 0.4, r = sr, pi = 0.3, pr = spr, ir = 0.1, e = 1)

gen <- function(s, np, ni, nr) {
  y <- array(rnorm(np * ni * nr, 0, sqrt(s["e"])), c(np, ni, nr))
  p <- rnorm(np, 0, sqrt(s["p"])); i <- rnorm(ni, 0, sqrt(s["i"])); r <- rnorm(nr, 0, sqrt(s["r"]))
  pi <- matrix(rnorm(np * ni, 0, sqrt(s["pi"])), np); pr <- matrix(rnorm(np * nr, 0, sqrt(s["pr"])), np)
  ir <- matrix(rnorm(ni * nr, 0, sqrt(s["ir"])), ni)
  for (k in 1:nr) y[, , k] <- y[, , k] + outer(p, rep(1, ni)) + outer(rep(1, np), i) + r[k] + pi +
    outer(pr[, k], rep(1, ni)) + outer(rep(1, np), ir[, k])
  y
}
coef_true <- function(s) {
  d <- s["pi"] / ni + s["pr"] / nr + s["e"] / (ni * nr)
  D <- d + s["i"] / ni + s["r"] / nr + s["ir"] / (ni * nr)
  unname(c(s["p"] / (s["p"] + d), s["p"] / (s["p"] + D)))
}
fac <- gt_facets(c("Persons", "Items", "Raters"), c("P", "I", "R"), c(np, ni, nr), rep(Inf, 3))
md <- gt_parse_measurement("P/IR", fac)
comps <- function(y) { an <- gt_analyze(fac, arr = y); v <- setNames(an$rand, names(an$srcs))
  c(p = v[["P"]], i = v[["I"]], r = v[["R"]], pi = v[["PI"]], pr = v[["PR"]], ir = v[["IR"]], e = v[["PIR"]]) }
fn <- function(y) { g <- gt_gstudy(gt_analyze(fac, arr = y), md); c(g$coef_rel, g$coef_abs) }
resamp <- function(y, dims) { for (k in dims) { l <- rep(list(TRUE), 3); l[[k]] <- sample(dim(y)[k], replace = TRUE)
  y <- do.call(`[`, c(list(y), l, list(drop = FALSE))) }; y }
q95 <- function(M) apply(M, 2, quantile, c(.025, .975), na.rm = TRUE)
safe <- function(y) tryCatch(fn(y), error = function(e) c(NA, NA))

tr <- coef_true(s); set.seed(2026)
hit <- matrix(NA, R, 6); wid <- matrix(NA, R, 6); est <- matrix(NA, R, 2); t0 <- Sys.time()
for (rep in 1:R) {
  y <- gen(s, np, ni, nr); est[rep, ] <- fn(y); vc <- pmax(comps(y), 0)
  bPI  <- t(replicate(B, safe(resamp(y, 1:2))))
  bPIR <- t(replicate(B, safe(resamp(y, 1:3))))
  bPAR <- t(replicate(B, safe(gen(vc, np, ni, nr))))
  L <- list(q95(bPI), q95(bPIR), q95(bPAR))
  for (k in 1:3) for (j in 1:2) { hit[rep, (k - 1) * 2 + j] <- L[[k]][1, j] <= tr[j] && tr[j] <= L[[k]][2, j]
    wid[rep, (k - 1) * 2 + j] <- L[[k]][2, j] - L[[k]][1, j] }
  if (rep %% 25 == 0 || rep == 10) cat(sprintf("[%s] nr=%d spr=%g sr=%g: %d/%d data sets, %.1f min elapsed\n",
    format(Sys.time(), "%H:%M"), nr, spr, sr, rep, R, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
cm <- colMeans(hit, na.rm = TRUE); wm <- colMeans(wid, na.rm = TRUE)
out <- data.frame(nr = nr, s2_pr = spr, s2_r = sr, np = np, ni = ni, R = R, B = B, true_rel = tr[1], true_abs = tr[2],
  mean_est_rel = mean(est[, 1]), mean_est_abs = mean(est[, 2]),
  cov_rel_PI = cm[1], cov_abs_PI = cm[2], cov_rel_PIR = cm[3], cov_abs_PIR = cm[4], cov_rel_PAR = cm[5], cov_abs_PAR = cm[6],
  w_rel_PI = wm[1], w_abs_PI = wm[2], w_rel_PIR = wm[3], w_abs_PIR = wm[4], w_rel_PAR = wm[5], w_abs_PAR = wm[6])
print(t(out), digits = 3)
write.csv(out, sprintf("validation/simR_%d_%g_%g_%d_%d_B%d.csv", nr, spr, sr, np, ni, B), row.names = FALSE)
