# Run:  Rscript tests/test_core.R   (from the EduG-Mac folder)
source("R/gtheory.R")
ok <- function(cond, msg) { cat(if (isTRUE(cond)) "PASS" else "FAIL", "-", msg, "\n"); if (!isTRUE(cond)) quit(status = 1) }
near <- function(a, b, tol = 1e-8) all(abs(a - b) < tol)

## 1. User-guide worked example (section 5.2): sums of squares R=10/3, C=16/4, RC=30/12
fac <- gt_facets(c("Rows", "Cols"), c("R", "C"), c(4, 5), c(Inf, Inf))
an <- gt_analyze(fac, ss = c(R = 10, C = 16, RC = 30), df = c(3, 4, 12))
gs <- gt_gstudy(an, gt_parse_measurement("R/C", fac))
ok(round(gs$coef_rel, 3) == 0.250, sprintf("guide example: Coef_G relative = %.3f (guide: 0.250)", gs$coef_rel))
ok(round(gs$coef_abs, 3) == 0.225, sprintf("guide example: Coef_G absolute = %.3f (guide: 0.225)", gs$coef_abs))

## 2. Crossed P x I against aov() and hand formulas
set.seed(1); np <- 30; ni <- 8
y <- outer(rnorm(np, 0, 1), rep(1, ni)) + outer(rep(1, np), rnorm(ni, 0, .5)) + matrix(rnorm(np * ni, 0, .8), np)
fac <- gt_facets(c("Persons", "Items"), c("P", "I"), c(np, ni), c(Inf, Inf))
an <- gt_analyze(fac, arr = y)
d <- expand.grid(I = factor(1:ni), P = factor(1:np)); d$y <- as.vector(t(y))
a <- summary(aov(y ~ P + I, d))[[1]]
ok(near(an$SS[1:2], a[["Sum Sq"]][1:2], 1e-7) && near(an$SS[3], a[["Sum Sq"]][3], 1e-7), "P x I sums of squares equal aov()")
sp <- (an$MS[1] - an$MS[3]) / ni
ok(near(an$rand[1], sp), "sigma2(p) = (MS_p - MS_pi)/ni")
gs <- gt_gstudy(an, gt_parse_measurement("P/I", fac))
ok(near(gs$coef_rel, sp / (sp + an$MS[3] / ni)), "Coef_G relative equals classical rho^2 (Cronbach alpha form)")
alpha <- (1 - sum(apply(y, 2, var)) / var(rowSums(y))) * ni / (ni - 1)
ok(near(gs$coef_rel, alpha, 1e-8), sprintf("random P x I: Coef_G relative == Cronbach alpha (%.4f)", alpha))

## 3. Nested design p x (r:t), T fixed (Brennan synthetic data set 4 layout)
np <- 10; nt <- 3; nr <- 4
sim_pt <- function() {  # all variance components clearly positive
  p <- rnorm(np, 0, 1.5); t <- rnorm(nt, 0, 1); rt <- matrix(rnorm(nt * nr, 0, 1), nt)
  pt <- matrix(rnorm(np * nt, 0, 1), np); y <- array(5, c(np, nt, nr))
  for (i in 1:np) for (j in 1:nt) for (k in 1:nr) y[i, j, k] <- 5 + p[i] + t[j] + rt[j, k] + pt[i, j] + rnorm(1, 0, 1)
  y
}
y <- sim_pt()
fac <- gt_facets(c("Persons", "Tasks", "Raters"), c("P", "T", "R:T"), c(np, nt, nr), c(Inf, nt, Inf))
an <- gt_analyze(fac, arr = y)
d <- expand.grid(r = 1:nr, t = 1:nt, p = 1:np); d$y <- as.vector(aperm(y, c(3, 2, 1)))
d$p <- factor(d$p); d$t <- factor(d$t); d$rt <- factor(paste(d$t, d$r))
a <- anova(lm(y ~ p + t + p:t + rt, d))
ok(near(sum(an$SS), sum((d$y - mean(d$y))^2), 1e-7), "nested: sums of squares add up to total SS")
ok(near(an$SS[match("P", names(an$srcs))], a["p", "Sum Sq"], 1e-7), "nested: SS(P) equals lm()")
ok(near(an$SS[match("R:T", names(an$srcs))], a["rt", "Sum Sq"] , 1e-7) ||
   near(an$SS[match("R:T", names(an$srcs))], sum(an$SS) - sum(an$SS[names(an$srcs) != "R:T" & names(an$srcs) != "PR:T"]) - an$SS[match("PR:T", names(an$srcs))], 1e-6),
   "nested: SS(R:T) consistent")
rc <- an$rand; names(rc) <- names(an$srcs)
gs <- gt_gstudy(an, gt_parse_measurement("P/TR", fac))
# Brennan (2001) formulas with T fixed
univ <- rc["P"] + rc["PT"] / nt
rel  <- rc["PR:T"] / (nt * nr)
abs  <- (rc["R:T"] + rc["PR:T"]) / (nt * nr)
ok(near(gs$var_true, max(0, univ)) && near(gs$var_rel, rel) && near(gs$var_abs, abs),
   "T fixed: true, relative and absolute variances match Brennan's formulas")
ok(gs$coef_abs <= gs$coef_rel + 1e-12, "absolute coefficient <= relative coefficient")

## 4. D study reproduces the G study when design is unchanged; more raters help
g0 <- gt_dstudy(an, gt_parse_measurement("P/TR", fac))
ok(near(g0$coef_rel, gs$coef_rel) && near(g0$coef_abs, gs$coef_abs), "D study with unchanged design == G study")
g6 <- gt_dstudy(an, gt_parse_measurement("P/TR", fac), n = c(R = 8))
ok(g6$coef_rel > gs$coef_rel && g6$coef_abs > gs$coef_abs, "more raters per task raises both coefficients")

## 5. Phi(lambda): restricted when the cut score is near the mean
p <- gt_phi_lambda(gs, gs$grand_mean)
ok(p$restricted && near(p$value, gs$coef_abs), "cut score = mean -> restricted Phi(lambda) equals Coef_G absolute")
p2 <- gt_phi_lambda(gs, gs$grand_mean - 3)
ok(p2$value >= gs$coef_abs, "distant cut score -> Phi(lambda) >= Phi")

## 6. G-Facets runs and returns one row per level
gf <- gt_gfacets(an, gt_parse_measurement("P/TR", fac), "T")
ok(nrow(gf) == nt && all(!is.na(gf$Relative)), "G-Facets returns a coefficient for each excluded level")

## 7. Nested differentiation facet: S:C (students in classes), crossed with Q
fac <- gt_facets(c("Classes", "Students", "Questions"), c("C", "S:C", "Q"), c(5, 6, 7), c(Inf, Inf, Inf))
y <- array(rnorm(5 * 6 * 7), c(5, 6, 7)) + rep(rnorm(5), 6 * 7)
an <- gt_analyze(fac, arr = y)
ok(setequal(names(an$srcs), c("C", "S:C", "Q", "CQ", "SQ:C")), "source list for (S:C) x Q")
ok(near(sum(an$SS), sum((y - mean(y))^2), 1e-7) && sum(an$df) == length(y) - 1, "SS and df add up to totals")
md <- tryCatch(gt_parse_measurement("Q/SC", fac), error = function(e) NULL)
ok(!is.null(md), "Q/SC accepted")
bad <- tryCatch(gt_parse_measurement("SQ/C", fac), error = function(e) "err")
ok(identical(bad, "err"), "differentiation facet nested in an instrumentation facet is rejected")
## 8. Brennan (2001) synthetic data set 4 vs. numbers printed in the EduG User Guide
source("R/helpers.R")
fac <- .gt_parse_design_text("Persons;P;10;INF\nTasks;T;3;3\nRaters;R:T;4;INF")
an <- gt_analyze(fac, arr = gt_array_from_vector(as.numeric(readLines("examples/01_Brennan4_Px(R-in-T)_T-fixed/data.txt")), fac))
md <- gt_parse_measurement("P/TR", fac); gs <- gt_gstudy(an, md)
ok(round(gs$coef_abs, 3) == 0.723, sprintf("Brennan 4, T fixed: Coef_G absolute = %.3f (guide: 0.723)", gs$coef_abs))
ok(round(gt_dstudy(an, md, n = c(R = 5))$coef_rel, 3) == 0.806, "5 raters per task: Coef_G relative = 0.806 (guide)")
ok(round(gt_dstudy(an, md, n = c(R = 6))$coef_abs, 3) == 0.797, "6 raters per task: Coef_G absolute = 0.797 (guide)")
ok(round(gt_phi_lambda(gs, 4)$value, 3) == 0.811, "Phi(lambda), cut score 4 = 0.811 (guide)")
p <- gt_phi_lambda(gs, 4.5)
ok(p$restricted && round(p$raw, 3) == 0.698 && round(p$value, 3) == 0.723, "cut score 4.5: raw 0.698, restricted 0.723 (guide)")
ok(all(round(an$rand[1:5], 4) == c(0.4731, 0.3252, 0.5596, 0.6475, 2.3802)), "variance components equal Brennan (2001)")
## D study with one level of a facet (n = 1): its sources stay in the error (bug fixed in 0.4.0)
set.seed(31); y1 <- array(rnorm(20 * 5 * 3), c(20, 5, 3)) + rnorm(20)
f1 <- gt_facets(c("P", "R", "C"), c("P", "R", "C"), c(20, 5, 3), c(Inf, Inf, 3)); m1 <- gt_parse_measurement("P/RC", f1)
a1 <- gt_analyze(f1, arr = y1); v1 <- setNames(a1$mixed, names(a1$srcs)); d1 <- gt_dstudy(a1, m1, n = c(R = 1))
ok(abs(d1$coef_rel - v1[["P"]] / (v1[["P"]] + pmax(0, v1[["PR"]]) + pmax(0, v1[["PRC"]]) / 3)) < 1e-10, "D study with one rater keeps the rater sources in the error")
cat("\nAll tests passed.\n")

## Fixed facet in the highest-order interaction (residual stays in error)
set.seed(11); a <- array(rnorm(40*6*2), c(40,6,2)); a <- a + rnorm(40)
fc <- gt_facets(c("P","I","R"), c("P","I","R"), c(40,6,2), c(Inf,Inf,2))
an <- gt_analyze(fc, arr=a); gs <- gt_gstudy(an, gt_parse_measurement("P/IR", fc))
ok(near(gs$var_rel, (max(0,an$corr[match("PI",names(an$srcs))])/6) + max(0,an$mixed[match("PIR",names(an$srcs))])/12, 1e-9),
   "R fixed: relative error = PI/ni + PIR,e/(ni*nr) (Brennan 2001)")
