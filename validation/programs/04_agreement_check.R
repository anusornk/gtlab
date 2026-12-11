# GTLab 0.4.0: check gt_agreement() against psych::ICC() and psych::cohen.kappa() (reviewer request, BRM).
# Run from the GTLab folder: Rscript validation/programs/04_agreement_check.R
source("R/gtheory.R"); source("R/agreement.R"); source("R/helpers.R")
suppressPackageStartupMessages(library(psych))
gen <- function(np, ni = 15, s2p = 1, s2i = .4, delta = 0, s2pr = .5, s2pi = .3, s2ir = .1, s2e = 1, nr = 2) {
  p <- rnorm(np, 0, sqrt(s2p)); i <- rnorm(ni, 0, sqrt(s2i)); r <- seq(-delta / 2, delta / 2, length.out = nr)
  pi_ <- matrix(rnorm(np * ni, 0, sqrt(s2pi)), np); pr <- matrix(rnorm(np * nr, 0, sqrt(s2pr)), np)
  ir <- matrix(rnorm(ni * nr, 0, sqrt(s2ir)), ni); a <- array(0, c(np, ni, nr))
  for (k in 1:nr) a[, , k] <- outer(p, rep(1, ni)) + outer(rep(1, np), i) + r[k] + pi_ + outer(pr[, k], rep(1, ni)) +
    outer(rep(1, np), ir[, k]) + matrix(rnorm(np * ni, 0, sqrt(s2e)), np)
  a }
res <- NULL
for (nr in 2:4) for (s in 1:3) {
  set.seed(100 * nr + s); a <- gen(50, nr = nr, delta = 0.5)
  fac <- gt_facets(c("Persons", "Items", "Raters"), c("P", "I", "R"), c(50, 15, nr), rep(Inf, 3)); md <- gt_parse_measurement("P/IR", fac)
  ag <- gt_agreement(a, fac, md, rater = "R")
  M <- apply(a, c(1, 3), mean); ps <- psych::ICC(M, lmer = FALSE)$results
  ref <- c(ps$ICC[ps$type == "ICC2"], ps$ICC[ps$type == "ICC2k"], ps$ICC[ps$type == "ICC3"], ps$ICC[ps$type == "ICC3k"])
  res <- rbind(res, data.frame(check = "ICC (4 forms)", raters = nr, seed = s, maxdiff = max(abs(unname(ag$icc) - ref))))
  ai <- pmin(pmax(round(a + 3), 1), 6)                       # integer scores 1-6 for kappa
  agi <- gt_agreement(ai, fac, md, rater = "R")
  flat <- matrix(aperm(ai, c(1, 2, 3)), ncol = nr); pairs <- which(upper.tri(diag(nr)), arr.ind = TRUE)
  cats <- sort(unique(as.vector(ai)))
  kp <- mean(sapply(seq_len(nrow(pairs)), function(j) {
    x <- factor(flat[, pairs[j, 1]], cats); y <- factor(flat[, pairs[j, 2]], cats)
    K <- length(cats); W <- outer(1:K, 1:K, function(i, j) 1 - (i - j)^2 / (K - 1)^2)
    psych::cohen.kappa(cbind(as.integer(x), as.integer(y)), w = W, levels = 1:K)$weighted.kappa }))
  res <- rbind(res, data.frame(check = "Quadratic weighted kappa", raters = nr, seed = s, maxdiff = abs(agi$kappa - kp)))
}
print(res, digits = 3)
s <- aggregate(maxdiff ~ check, res, max); print(s, digits = 3)
write.csv(res, "validation/programs/output/agreement_check.csv", row.names = FALSE)
