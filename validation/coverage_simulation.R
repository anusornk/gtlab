# GTLab coverage simulation for bootstrap intervals of Coef_G (P x I, both facets random).
# Usage: Rscript validation/coverage_simulation.R <replications> <bootstrap resamples> <persons> <items>
# Example (about 7 minutes): Rscript validation/coverage_simulation.R 400 200 50 10
# Compares gt_ci() resampling persons only with gt_ci(facets = c("P","I")) against the true population coefficients.
source("R/gtheory.R"); source("R/agreement.R")
args <- commandArgs(TRUE); R <- as.integer(args[1]); B <- as.integer(args[2]); np <- as.integer(args[3]); ni <- as.integer(args[4])
sp <- 1; si <- .5; se <- 1.2
truth <- sp / (sp + se / ni)                    # relative coefficient for ni items
fac <- gt_facets(c("P","I"), c("P","I"), c(np, ni), c(Inf, Inf)); md <- gt_parse_measurement("P/I", fac)
fn <- function(a) { g <- gt_gstudy(gt_analyze(fac, arr = a), md); c(g$coef_rel, g$coef_abs) }
truth_abs <- sp / (sp + (si + se) / ni)
res <- matrix(NA, R, 6); colnames(res) <- c("pers_lo","pers_hi","both_lo","both_hi","est","dummy")
set.seed(100)
t0 <- Sys.time(); out <- vector("list", R)
for (r in 1:R) {
  y <- outer(rnorm(np, 0, sqrt(sp)), rep(1, ni)) + outer(rep(1, np), rnorm(ni, 0, sqrt(si))) + matrix(rnorm(np*ni, 0, sqrt(se)), np)
  c1 <- gt_ci(fn, y, fac, md, B = B, seed = r)
  c2 <- gt_ci(fn, y, fac, md, B = B, seed = r, facets = c("P","I"))
  out[[r]] <- c(est = fn(y)[1], pl = c1$q[1,1], ph = c1$q[2,1], bl = c2$q[1,1], bh = c2$q[2,1],
                estA = fn(y)[2], pla = c1$q[1,2], pha = c1$q[2,2], bla = c2$q[1,2], bha = c2$q[2,2])
}
o <- do.call(rbind, out)
cat(sprintf("np=%d ni=%d R=%d B=%d  truth rel=%.3f abs=%.3f  (%.0f s)\n", np, ni, R, B, truth, truth_abs, as.numeric(Sys.time()-t0, units="secs")))
cat(sprintf("mean estimate rel=%.3f abs=%.3f\n", mean(o[,"est"]), mean(o[,"estA"])))
cov <- function(l,h,t) mean(l <= t & t <= h)
cat(sprintf("REL coverage: persons-only %.3f | persons+items %.3f\n", cov(o[,"pl"],o[,"ph"],truth), cov(o[,"bl"],o[,"bh"],truth)))
cat(sprintf("ABS coverage: persons-only %.3f | persons+items %.3f\n", cov(o[,"pla"],o[,"pha"],truth_abs), cov(o[,"bla"],o[,"bha"],truth_abs)))
cat(sprintf("mean width REL: %.3f | %.3f ; ABS: %.3f | %.3f\n", mean(o[,"ph"]-o[,"pl"]), mean(o[,"bh"]-o[,"bl"]), mean(o[,"pha"]-o[,"pla"]), mean(o[,"bha"]-o[,"bla"])))
cat(sprintf("mean interval centre vs estimate (REL): persons-only %.3f | both %.3f ; est %.3f\n", mean((o[,"pl"]+o[,"ph"])/2), mean((o[,"bl"]+o[,"bh"])/2), mean(o[,"est"])))
