# GTLab: why the mean estimate of the relative coefficient lies below its analytic value (Section 5.2).
# Usage from the GTLab folder:  Rscript validation/ratio_bias.R
# Design of Section 5.2: p x i x r, 50 persons, 15 items, 2 random raters, delta = 0, 500 replications.
# The coefficient is computed twice from the same estimates: as GTLab does (negative components set to
# zero when the error variance is formed) and with negative estimates kept.  If setting negatives to zero
# caused the shortfall, the second mean would be closer to the analytic value.
for (f in c("gtheory", "helpers")) source(file.path("R", paste0(f, ".R")), encoding = "UTF-8")
gen <- function(np, ni = 15, s2p = 1, s2i = .4, delta = 0, s2pr = .5, s2pi = .3, s2ir = .1, s2e = 1) {
  p <- rnorm(np, 0, sqrt(s2p)); i <- rnorm(ni, 0, sqrt(s2i)); r <- c(-delta / 2, delta / 2)
  pi_ <- matrix(rnorm(np * ni, 0, sqrt(s2pi)), np); pr <- matrix(rnorm(np * 2, 0, sqrt(s2pr)), np); ir <- matrix(rnorm(ni * 2, 0, sqrt(s2ir)), ni)
  a <- array(0, c(np, ni, 2))
  for (k in 1:2) a[, , k] <- outer(p, rep(1, ni)) + outer(rep(1, np), i) + r[k] + pi_ + outer(pr[, k], rep(1, ni)) + outer(rep(1, np), ir[, k]) + matrix(rnorm(np * ni, 0, sqrt(s2e)), np)
  a }
fac <- gt_facets(c("Persons", "Items", "Raters"), c("P", "I", "R"), n = c(50, 15, 2), N = rep(Inf, 3))
md <- gt_parse_measurement("P/IR", fac)
out <- NULL
for (s2pr in c(.05, .25, .5, 1)) {
  truth <- 1 / (1 + .3 / 15 + s2pr / 2 + 1 / 30)
  set.seed(2026); z <- t(replicate(500, {
    an <- gt_analyze(fac, arr = gen(50, s2pr = s2pr)); v <- setNames(an$rand, names(an$srcs))
    raw <- v[["P"]] / (v[["P"]] + v[["PI"]] / 15 + v[["PR"]] / 2 + v[["PIR"]] / 30)
    c(gtlab = gt_gstudy(an, md)$coef_rel, raw = raw, neg = any(v[c("PI", "PR")] < 0), err = v[["PI"]] / 15 + v[["PR"]] / 2 + v[["PIR"]] / 30)
  }))
  out <- rbind(out, data.frame(s2pr = s2pr, analytic = truth, mean_gtlab = mean(z[, "gtlab"]), mean_negatives_kept = mean(z[, "raw"]),
                               share_negative = mean(z[, "neg"]), mean_error = mean(z[, "err"]), true_error = .3 / 15 + s2pr / 2 + 1 / 30))
}
print(out, digits = 4)
utils::write.csv(out, file.path("validation", "ratio_bias.csv"), row.names = FALSE)
