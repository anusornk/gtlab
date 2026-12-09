# GTLab extended simulations (version 0.2.0).  Usage from the GTLab folder:
#   Rscript validation/simulation_extended.R A <sp> <si> <se> <np> <ni> <R> <B>   # bootstrap coverage, complete p x i
#   Rscript validation/simulation_extended.R B <R> <missing_fraction>             # Henderson 1 versus REML, incomplete p x i
# A: percentile intervals resampling persons only, percentile intervals resampling persons and items,
#    and "basic" (reflected) intervals resampling both.  B: bias and RMSE of components and coefficients.
source("R/gtheory.R"); source("R/agreement.R")
a <- commandArgs(TRUE); mode <- a[1]
gen <- function(np, ni, sp, si, se) outer(rnorm(np, 0, sqrt(sp)), rep(1, ni)) + outer(rep(1, np), rnorm(ni, 0, sqrt(si))) + matrix(rnorm(np * ni, 0, sqrt(se)), np)
if (mode == "A") {
  sp <- as.numeric(a[2]); si <- as.numeric(a[3]); se <- as.numeric(a[4]); np <- as.integer(a[5]); ni <- as.integer(a[6]); R <- as.integer(a[7]); B <- as.integer(a[8])
  fac <- gt_facets(c("P", "I"), c("P", "I"), c(np, ni), c(Inf, Inf)); md <- gt_parse_measurement("P/I", fac)
  fn <- function(y) { g <- gt_gstudy(gt_analyze(fac, arr = y), md); c(g$coef_rel, g$coef_abs) }
  tr <- c(sp / (sp + se / ni), sp / (sp + (si + se) / ni))
  set.seed(2026); hit <- matrix(0, R, 6); est <- matrix(0, R, 2); wid <- matrix(0, R, 6)
  for (r in 1:R) {
    y <- gen(np, ni, sp, si, se); e <- fn(y); est[r, ] <- e
    c1 <- gt_ci(fn, y, fac, md, B = B, seed = r); c2 <- gt_ci(fn, y, fac, md, B = B, seed = r, facets = c("P", "I"))
    bas <- rbind(2 * e - apply(c2$draws, 2, quantile, .975), 2 * e - apply(c2$draws, 2, quantile, .025))
    L <- list(c1$q, c2$q, bas)
    for (k in 1:3) for (j in 1:2) { hit[r, (k - 1) * 2 + j] <- L[[k]][1, j] <= tr[j] && tr[j] <= L[[k]][2, j]; wid[r, (k - 1) * 2 + j] <- L[[k]][2, j] - L[[k]][1, j] }
  }
  out <- data.frame(sp = sp, si = si, se = se, np = np, ni = ni, R = R, B = B, true_rel = tr[1], true_abs = tr[2],
    mean_est_rel = mean(est[, 1]), mean_est_abs = mean(est[, 2]),
    cov_rel_persons = mean(hit[, 1]), cov_rel_both = mean(hit[, 3]), cov_rel_basic = mean(hit[, 5]),
    cov_abs_persons = mean(hit[, 2]), cov_abs_both = mean(hit[, 4]), cov_abs_basic = mean(hit[, 6]),
    w_rel_persons = mean(wid[, 1]), w_rel_both = mean(wid[, 3]), w_abs_persons = mean(wid[, 2]), w_abs_both = mean(wid[, 4]))
  print(t(out)); write.csv(out, sprintf("validation/simA_%g_%g_%g_%d_%d%s.csv", sp, si, se, np, ni, if (B != 150) sprintf("_B%d", B) else ""), row.names = FALSE)
} else {
  R <- as.integer(a[2]); pm <- as.numeric(a[3]); np <- 50; ni <- 10; sp <- 1; si <- .5; se <- 1.2
  fac <- gt_facets(c("P", "I"), c("P", "I"), c(np, ni), c(Inf, Inf))
  reml <- function(y, start) {                       # REML for y = mu + p + i + e, observed cells only
    ok <- which(!is.na(y)); pi_ <- row(y)[ok]; ii <- col(y)[ok]; v <- y[ok]; N <- length(v)
    Zp <- outer(pi_, seq_len(np), "=="); Zi <- outer(ii, seq_len(ni), "==")
    Kp <- tcrossprod(Zp * 1); Ki <- tcrossprod(Zi * 1)
    nll <- function(th) { s <- exp(th); V <- s[1] * Kp + s[2] * Ki + diag(s[3], N)
      ch <- tryCatch(chol(V), error = function(e) NULL); if (is.null(ch)) return(1e10)
      Vi1 <- backsolve(ch, forwardsolve(t(ch), rep(1, N))); xv <- sum(Vi1)
      Viy <- backsolve(ch, forwardsolve(t(ch), v)); b <- sum(Viy) / xv
      r <- v - b; Vir <- backsolve(ch, forwardsolve(t(ch), r))
      sum(log(diag(ch))) + .5 * log(xv) + .5 * sum(r * Vir) }
    o <- optim(log(pmax(start, 0.05)), nll, method = "Nelder-Mead", control = list(maxit = 400, reltol = 1e-8))
    exp(o$par) }
  set.seed(2026); res <- matrix(NA, R, 10)
  for (r in 1:R) {
    y <- gen(np, ni, sp, si, se); y[sample(length(y), round(pm * length(y)))] <- NA
    h <- gt_analyze(fac, arr = y)$rand[c("P", "I", "PI")]
    m <- tryCatch(reml(y, pmax(h, .1)), error = function(e) rep(NA, 3))
    co <- function(v) c(v[1] / (v[1] + max(v[3], 0) / ni), v[1] / (v[1] + (max(v[2], 0) + max(v[3], 0)) / ni))
    h0 <- pmax(h, 0); res[r, ] <- c(h, co(h0), m, co(m)) }
  tr <- c(sp, si, se, sp / (sp + se / ni), sp / (sp + (si + se) / ni))
  nm <- c("sigma2_p", "sigma2_i", "sigma2_pi_e", "coef_rel", "coef_abs")
  f <- function(M, lab) data.frame(method = lab, quantity = nm, truth = tr, bias = colMeans(M) - tr, rmse = sqrt(colMeans((t(t(M) - tr))^2)))
  out <- rbind(f(res[, c(1:3, 4:5)], "Henderson 1"), f(res[, c(6:8, 9:10)], "REML"))
  cat(sprintf("p x i, %d x %d, %.0f%% missing, %d replications\n", np, ni, 100 * pm, R)); print(out, digits = 3)
  write.csv(out, sprintf("validation/simB_%g.csv", pm), row.names = FALSE) }
