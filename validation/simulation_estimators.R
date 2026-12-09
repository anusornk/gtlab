# GTLab: Henderson's Method 1 versus REML for incomplete p x i data (Section 5.4), with Monte Carlo
# standard errors.  Usage from the GTLab folder:
#   Rscript validation/simulation_estimators.R [replications, default 1000]
# Both estimators are those of GTLab (gt_analyze(..., missing = "henderson") and gt_reml()), applied to
# the same data sets, so the comparison is paired.  Coefficients are for the planned 10 items.
# Writes validation/simC_estimators.csv (summary) and validation/simC_replications.csv (every replication).
for (f in c("gtheory", "helpers")) source(file.path("R", paste0(f, ".R")), encoding = "UTF-8")
a <- commandArgs(TRUE); R <- if (length(a)) as.integer(a[1]) else 1000L
np <- 50; ni <- 10; sp <- 1; si <- .5; se <- 1.2
fac <- gt_facets(c("P", "I"), c("P", "I"), c(np, ni), c(Inf, Inf)); md <- gt_parse_measurement("P/I", fac)
gen <- function() outer(rnorm(np, 0, sqrt(sp)), rep(1, ni)) + outer(rep(1, np), rnorm(ni, 0, sqrt(si))) + matrix(rnorm(np * ni, 0, sqrt(se)), np)
truth <- c(sigma2_p = sp, sigma2_i = si, sigma2_pi_e = se, coef_rel = sp / (sp + se / ni), coef_abs = sp / (sp + (si + se) / ni))
est <- function(an) { g <- gt_gstudy(an, md); c(an$rand, g$coef_rel, g$coef_abs) }

reps <- list(); t0 <- Sys.time()
for (pm in c(.2, .4)) {
  set.seed(2026)
  for (r in seq_len(R)) {
    y <- gen(); y[sample(length(y), round(pm * length(y)))] <- NA
    h <- est(gt_analyze(fac, arr = y, missing = "henderson"))
    m <- est(suppressWarnings(gt_reml(fac, y)))
    reps[[length(reps) + 1]] <- data.frame(missing = pm, rep = r, quantity = names(truth), truth = truth,
                                           henderson = h, reml = m, row.names = NULL)
  }
}
reps <- do.call(rbind, reps)
utils::write.csv(reps, file.path("validation", "simC_replications.csv"), row.names = FALSE)

# Summary with Monte Carlo standard errors; the RMSE ratio's standard error is from a paired bootstrap
# over replications (2,000 draws).
set.seed(1)
summ <- do.call(rbind, lapply(split(reps, list(reps$missing, reps$quantity), drop = TRUE), function(d) {
  eh <- d$henderson - d$truth; er <- d$reml - d$truth; n <- nrow(d)
  rm <- function(e) sqrt(mean(e^2))
  ratio <- rm(eh) / rm(er)
  bt <- replicate(2000, { i <- sample(n, replace = TRUE); rm(eh[i]) / rm(er[i]) })
  data.frame(missing = d$missing[1], quantity = d$quantity[1], truth = d$truth[1], R = n,
             H1_bias = mean(eh), H1_bias_mcse = sd(eh) / sqrt(n), H1_rmse = rm(eh),
             REML_bias = mean(er), REML_bias_mcse = sd(er) / sqrt(n), REML_rmse = rm(er),
             rmse_ratio = ratio, rmse_ratio_mcse = sd(bt), rmse_ratio_lo = unname(quantile(bt, .025)), rmse_ratio_hi = unname(quantile(bt, .975)))
}))
summ <- summ[order(summ$missing, match(summ$quantity, names(truth))), ]; rownames(summ) <- NULL
utils::write.csv(summ, file.path("validation", "simC_estimators.csv"), row.names = FALSE)
print(summ, digits = 3)
cat(sprintf("\n%d replications per condition, %.0f s\n", R, as.numeric(Sys.time() - t0, units = "secs")))
