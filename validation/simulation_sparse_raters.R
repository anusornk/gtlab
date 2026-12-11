# GTLab 0.4.0: estimators and coefficients when missing scores come from rater assignment (reviewer request, BRM).
# Usage from the GTLab folder:  Rscript validation/simulation_sparse_raters.R <design> <R>
#   design = "random" : each person is scored by 2 of 8 raters drawn at random
#   design = "chain"  : persons in 8 blocks; block k is scored by raters k and k+1 (mod 8), a linked design
# Persons x raters, one score per cell; s2_p = 1, s2_r = 0.3, s2_pr,e = 1; 96 persons, 8 raters, 2 raters per person.
# For each data set: Henderson's Method 1 and REML components; coefficients with the declared 8 raters
# (GTLab's "planned" basis) and with the observed harmonic-mean number of raters per person ("observed" basis).
# Population values are for 2 raters per person, the design actually used.
source("R/gtheory.R"); source("R/agreement.R"); source("R/helpers.R")
a <- commandArgs(TRUE); design <- a[1]; R <- as.integer(a[2])
np <- 96L; nr <- 8L; k <- 2L; s <- c(p = 1, r = 0.3, e = 1)
fac <- gt_facets(c("Persons", "Raters"), c("P", "R"), c(np, nr), c(Inf, Inf)); md <- gt_parse_measurement("P/R", fac)
assign <- function() {
  m <- matrix(FALSE, np, nr)
  if (design == "random") for (i in 1:np) m[i, sample(nr, k)] <- TRUE
  else { blk <- rep(1:nr, length.out = np); for (i in 1:np) m[i, c(blk[i], blk[i] %% nr + 1)] <- TRUE }
  m }
truth <- c(s, rel = unname(s["p"] / (s["p"] + s["e"] / k)), abs = unname(s["p"] / (s["p"] + (s["r"] + s["e"]) / k)))
set.seed(2026); res <- array(NA, c(R, 2, 7), dimnames = list(NULL, c("H1", "REML"), c("p", "r", "e", "rel_planned", "abs_planned", "rel_observed", "abs_observed")))
t0 <- Sys.time()
for (rep in 1:R) {
  y <- outer(rnorm(np, 0, sqrt(s["p"])), rep(1, nr)) + outer(rep(1, np), rnorm(nr, 0, sqrt(s["r"]))) + matrix(rnorm(np * nr, 0, sqrt(s["e"])), np)
  y[!assign()] <- NA
  for (est in c("H1", "REML")) {
    an <- tryCatch(gt_analyze(fac, arr = y, missing = if (est == "H1") "henderson" else "reml"), error = function(e) NULL)
    if (is.null(an)) next
    v <- setNames(an$rand, names(an$srcs))
    g1 <- gt_gstudy(an, md); g2 <- gt_gstudy(an, md, n_basis = "observed")
    res[rep, est, ] <- c(v[["P"]], v[["R"]], v[["PR"]], g1$coef_rel, g1$coef_abs, g2$coef_rel, g2$coef_abs)
  }
  if (rep %% 100 == 0) cat(sprintf("[%s] %s: %d/%d, %.1f min\n", format(Sys.time(), "%H:%M"), design, rep, R, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
tv <- c(truth[c("p", "r", "e")], truth["rel"], truth["abs"], truth["rel"], truth["abs"])
out <- do.call(rbind, lapply(c("H1", "REML"), function(est) {
  M <- res[, est, ]; data.frame(design = design, estimator = est, quantity = colnames(M), truth = tv,
    mean = colMeans(M, na.rm = TRUE), bias = colMeans(M, na.rm = TRUE) - tv,
    rmse = sqrt(colMeans(sweep(M, 2, tv)^2, na.rm = TRUE)), failed = sum(is.na(M[, 1]))) }))
print(out, digits = 3, row.names = FALSE)
write.csv(out, sprintf("validation/simS_%s.csv", design), row.names = FALSE)
