# =============================================================================
# Replication script for
#   Koedsri, A. "GTLab: A Generalizability Theory Toolkit and Shiny Application in R"
# Run from the GTLab folder:   Rscript replication/replication.R [quick|full]
#   quick (default): Sections 4.1-4.3, 5.1, 5.3, 5.4 (Table 5), 5.5   (a few minutes)
#   full           : also the Monte Carlo study of Section 5.2 and the coverage study of
#                    Section 5.4 (Table 4); about one hour on two cores
# Only base R and the GTLab engine are used. Outputs go to replication/output/.
# =============================================================================
mode <- commandArgs(TRUE)[1]; if (is.na(mode)) mode <- "quick"
for (f in c("R/gtheory.R", "R/helpers.R", "R/agreement.R", "R/interpret.R", "R/about.R")) source(f, encoding = "UTF-8")
out <- "replication/output"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
cat("GTLab", APP_VERSION, "|", R.version.string, "\n")
sec <- function(x) cat("\n", strrep("=", 70), "\n", x, "\n", strrep("=", 70), "\n", sep = "")

## ---- Section 4.1: nested design with a fixed facet --------------------------------
sec("Section 4.1")
fac <- gt_facets(name = c("Persons", "Tasks", "Raters"), id = c("P", "T", "R:T"), n = c(10, 3, 4), N = c(Inf, 3, Inf))
y <- gt_array_from_vector(as.numeric(readLines("examples/01_Brennan4_Px(R-in-T)_T-fixed/data.txt")), fac)
an <- gt_analyze(fac, arr = y); md <- gt_parse_measurement("P/TR", fac)
cat(gt_report_design(fac, md), "\n\n"); cat(gt_report_anova(an), "\n\n")
gs <- gt_gstudy(an, md); cat(gt_report_gstudy(gs), "\n\n"); cat(gt_report_phi(gt_phi_lambda(gs, 4)), "\n\n")
for (r in c(2, 4, 6)) { g <- gt_dstudy(an, md, n = c(R = r)); cat(sprintf("R = %d: Coef_G relative = %.3f, absolute = %.3f\n", r, g$coef_rel, g$coef_abs)) }
est <- function(a) { x <- gt_gstudy(gt_analyze(fac, arr = a), md); c(x$coef_rel, x$coef_abs) }
ci <- gt_ci(est, y, fac, md, B = 500, seed = 1); print(round(ci$q, 3))
cat("\n", gt_apa_results(fac, md, an, gs, ci, gt_phi_lambda(gs, 4)), "\n")

## ---- Section 4.2: human and automated scorers -----------------------------------
sec("Section 4.2")
gen <- function(np, ni = 15, s2p = 1, s2i = .4, delta = 0, s2pr = .5, s2pi = .3, s2ir = .1, s2e = 1) {
  p <- rnorm(np, 0, sqrt(s2p)); i <- rnorm(ni, 0, sqrt(s2i)); r <- c(-delta / 2, delta / 2)
  pi_ <- matrix(rnorm(np * ni, 0, sqrt(s2pi)), np); pr <- matrix(rnorm(np * 2, 0, sqrt(s2pr)), np); ir <- matrix(rnorm(ni * 2, 0, sqrt(s2ir)), ni)
  a <- array(0, c(np, ni, 2))
  for (k in 1:2) a[, , k] <- outer(p, rep(1, ni)) + outer(rep(1, np), i) + r[k] + pi_ + outer(pr[, k], rep(1, ni)) + outer(rep(1, np), ir[, k]) + matrix(rnorm(np * ni, 0, sqrt(s2e)), np)
  a }
set.seed(2026); a <- gen(50)
for (N in c(Inf, 2)) {
  f2 <- gt_facets(c("Persons", "Items", "Raters"), c("P", "I", "R"), n = c(50, 15, 2), N = c(Inf, Inf, N))
  m2 <- gt_parse_measurement("P/IR", f2); g <- gt_gstudy(gt_analyze(f2, arr = a), m2)
  cat(sprintf("Raters %s: Coef_G relative = %.3f, absolute = %.3f\n", if (is.infinite(N)) "random" else "fixed ", g$coef_rel, g$coef_abs)) }
f2 <- gt_facets(c("Persons", "Items", "Raters"), c("P", "I", "R"), n = c(50, 15, 2), N = c(Inf, Inf, Inf)); m2 <- gt_parse_measurement("P/IR", f2)
cat(gt_report_agreement(gt_agreement(a, f2, m2)), "\n")

## ---- Section 4.3: missing scores, REML, and the results paragraph -----------------
sec("Section 4.3")
fr <- gt_facets(c("Persons", "Items", "Occasions"), c("P", "I", "O"), c(20, 6, 2), rep(Inf, 3)); mr <- gt_parse_measurement("P/IO", fr)
y9 <- gt_array_from_vector(as.numeric(readLines("examples/09_Primer-style_PxIxO_random/data.txt")), fr)
ym <- y9; set.seed(2026); ym[sample(length(ym), 24)] <- NA                       # 10% of the scores deleted at random
a_full <- gt_analyze(fr, arr = y9); a_reml <- gt_analyze(fr, arr = ym); a_h1 <- gt_analyze(fr, arr = ym, missing = "henderson")
tab <- data.frame(Source = names(a_full$srcs), Complete_ANOVA = a_full$rand, Missing_REML = a_reml$rand, SE_REML = a_reml$se, Missing_Henderson = a_h1$rand)
print(format(tab, digits = 3), row.names = FALSE)
cat(sprintf("Complete data: Coef_G relative = %.3f, absolute = %.3f\n", gt_gstudy(a_full, mr)$coef_rel, gt_gstudy(a_full, mr)$coef_abs))
gr <- gt_gstudy(a_reml, mr); cat(sprintf("REML: %d of %d scores, Coef_G relative = %.3f, absolute = %.3f, effective items = %.2f, occasions = %.2f\n",
  a_reml$n_obs, a_reml$n_cells, gr$coef_rel, gr$coef_abs, a_reml$fac$n[2], a_reml$fac$n[3]))
bf <- gt_boot_fun(fr, mr, a_reml); cir <- gt_ci(bf$fun, ym, fr, mr, B = 500, seed = 1, facets = gt_default_ci_facets(fr, mr))   # as in the application
cat("\n", gt_apa_results(fr, mr, a_reml, gr, cir), "\n")
cat("\nFacts sent to a language model (if the user asks for rewording):\n", gt_apa_facts(fr, mr, a_reml, gr, cir, warn = c(gt_warnings(a_reml, fr, mr, cir), bf$note)), "\n")
sc <- gt_script("Example 4.3", fr, mr, a_reml); cat("\nExported script:", length(sc), "lines; first lines:\n"); cat(head(sc, 10), sep = "\n")

## ---- Section 5.1: test suite --------------------------------------------------------
sec("Section 5.1 (test suite)")
for (t in c("test_core", "test_unbalanced", "test_features", "test_interpret")) {
  r <- system2("Rscript", file.path("tests", paste0(t, ".R")), stdout = TRUE, stderr = TRUE)
  cat(sprintf("%-16s %3d PASS  %d FAIL\n", t, sum(grepl("^PASS", r)), sum(grepl("^FAIL", r)))) }

## ---- Section 5.3: run time ----------------------------------------------------------------
sec("Section 5.3")
set.seed(2026); a <- gen(50); f3 <- gt_facets(c("Persons", "Items", "Raters"), c("P", "I", "R"), c(50, 15, 2), rep(Inf, 3)); m3 <- gt_parse_measurement("P/IR", f3)
t1 <- system.time(for (k in 1:100) gt_gstudy(gt_analyze(f3, arr = a), m3))[["elapsed"]] / 100
cat(sprintf("Complete 50 x 15 x 2 analysis: %.1f ms\n", 1000 * t1))
simarr <- function(fac, sd) { arr <- array(0, fac$n); s <- .gt_sources(fac); idx <- as.matrix(expand.grid(lapply(fac$n, seq_len)))
  for (k in seq_along(s)) { K <- match(s[[k]]$K, fac$letter); e <- array(rnorm(prod(fac$n[K]), 0, sd), fac$n[K]); arr[idx] <- arr[idx] + e[idx[, K, drop = FALSE]] }; arr }
for (nn in list(c(50, 10), c(300, 10), c(1000, 20), c(50, 10, 2))) {
  L <- c("P", "I", "O")[seq_along(nn)]; ff <- gt_facets(L, L, nn, rep(Inf, length(nn))); set.seed(1); yy <- simarr(ff, .8); yy[sample(length(yy), .2 * length(yy))] <- NA
  tt <- system.time(r <- gt_reml(ff, yy))[["elapsed"]]; th <- system.time(gt_henderson(ff, yy))[["elapsed"]]
  cat(sprintf("%-10s %6d scores, %4d random effects: REML %.2f s (%d iterations), Henderson %.3f s\n", paste(nn, collapse = "x"), sum(!is.na(yy)), r$reml$n_effects, tt, r$reml$iterations, th)) }

## ---- Section 5.4, Table 5: Henderson's Method 1 versus REML --------------------------------
sec("Section 5.4, Table 5")
fpi <- gt_facets(c("P", "I"), c("P", "I"), c(50, 10), c(Inf, Inf)); sp <- 1; si <- .5; se <- 1.2
tr <- c(sp, si, se, sp / (sp + se / 10), sp / (sp + (si + se) / 10))
co <- function(v) { v <- pmax(v, 0); c(v[1] / (v[1] + v[3] / 10), v[1] / (v[1] + (v[2] + v[3]) / 10)) }
t5 <- NULL
for (pm in c(.2, .4)) { set.seed(2026); R <- 300; H <- M <- matrix(NA, R, 5)
  for (r in 1:R) { yy <- outer(rnorm(50, 0, 1), rep(1, 10)) + outer(rep(1, 50), rnorm(10, 0, sqrt(si))) + matrix(rnorm(500, 0, sqrt(se)), 50)
    yy[sample(500, pm * 500)] <- NA; h <- gt_henderson(fpi, yy)$rand; m <- gt_reml(fpi, yy)$rand; H[r, ] <- c(h, co(h)); M[r, ] <- c(m, co(m)) }
  f <- function(X, lab) data.frame(missing = pm, method = lab, quantity = c("s2_p", "s2_i", "s2_pi_e", "rel", "abs"), truth = tr, bias = colMeans(X) - tr, rmse = sqrt(colMeans(t(t(X) - tr)^2)))
  t5 <- rbind(t5, f(H, "Henderson 1"), f(M, "REML")) }
print(format(t5, digits = 3), row.names = FALSE); write.csv(t5, file.path(out, "table5.csv"), row.names = FALSE)

## ---- Section 5.5: REML reaches the maximum of the restricted likelihood ----------------------
sec("Section 5.5")
ll_dense <- function(fac, arr) { ok <- !is.na(arr); obs <- which(ok, arr.ind = TRUE); yv <- arr[ok]; s <- .gt_sources(fac)
  Ks <- lapply(s, function(x) { g <- interaction(as.data.frame(obs[, match(x$K, fac$letter), drop = FALSE]), drop = TRUE); tcrossprod(model.matrix(~ g - 1)) })
  function(th) { V <- Reduce(`+`, Map(`*`, th, Ks)); ch <- chol(V); Vi <- chol2inv(ch); s1 <- sum(Vi); rr <- yv - sum(Vi %*% yv) / s1; -sum(log(diag(ch))) - .5 * log(s1) - .5 * sum(rr * (Vi %*% rr)) } }
designs <- list(function(n) gt_facets(c("P", "I"), c("P", "I"), n[1:2], c(Inf, Inf)), function(n) gt_facets(c("P", "I", "O"), c("P", "I", "O"), n, rep(Inf, 3)),
                function(n) gt_facets(c("P", "O", "I"), c("P", "O", "I:O"), n, rep(Inf, 3)), function(n) gt_facets(c("S", "P", "I"), c("S", "P:S", "I"), n, rep(Inf, 3)))
set.seed(99); st <- c(fitted = 0, refused = 0, below_max = 0); gap <- numeric(0); zero <- 0
for (it in 1:150) {
  k <- sample(4, 1); n <- c(sample(4:15, 1), sample(2:6, 1), sample(2:4, 1)); ff <- designs[[k]](n); s <- .gt_sources(ff); ns <- length(s)
  sds <- runif(ns) * rbinom(ns, 1, .6); sds[ns] <- runif(1, .3, 1.5); arr <- array(rnorm(prod(ff$n), 0, sds[ns]), ff$n); idx <- as.matrix(expand.grid(lapply(ff$n, seq_len)))
  for (j in seq_len(ns - 1)) { K <- match(s[[j]]$K, ff$letter); e <- array(rnorm(prod(ff$n[K]), 0, sds[j]), ff$n[K]); arr[idx] <- arr[idx] + e[idx[, K, drop = FALSE]] }
  arr[sample(length(arr), runif(1, .05, .7) * length(arr))] <- NA
  r <- tryCatch(suppressWarnings(gt_reml(ff, arr)), error = function(e) NULL)
  if (is.null(r)) { st["refused"] <- st["refused"] + 1; next }
  fl <- ll_dense(ff, arr); l0 <- fl(r$rand); best <- l0
  for (s3 in 1:3) { o <- optim(sqrt(r$rand) + runif(ns, 0, .4), function(p) { v <- p^2; v[ns] <- max(v[ns], 1e-6); -tryCatch(fl(v), error = function(e) -1e10) }, control = list(maxit = 3000, reltol = 1e-12)); best <- max(best, -o$value) }
  gap <- c(gap, best - l0); st["fitted"] <- st["fitted"] + 1; if (best - l0 > 1e-4) st["below_max"] <- st["below_max"] + 1; zero <- zero + any(r$rand[-ns] == 0) }
print(st); cat(sprintf("largest likelihood shortfall %.1e; data sets with at least one component on the boundary: %d\n", max(gap), zero))

## ---- full mode: Sections 5.2 and 5.4 (Table 4) ---------------------------------------
if (mode == "full") {
  sec("Section 5.2 (Monte Carlo study; 24 conditions x 500 replications)")
  est2 <- function(a, Nr) { np <- dim(a)[1]; fc <- gt_facets(c("Persons", "Items", "Raters"), c("P", "I", "R"), c(np, 15, 2), c(Inf, Inf, Nr))
    g <- gt_gstudy(gt_analyze(fc, arr = a), gt_parse_measurement("P/IR", fc)); pm <- apply(a, c(1, 3), mean); c(g$coef_rel, g$coef_abs, cor(pm[, 1], pm[, 2]), .gt_icc(pm)[1]) }
  grid <- expand.grid(s2pr = c(.05, .25, .5, 1), delta = c(0, .7), np = c(30, 50, 100))
  one <- function(k) { set.seed(1000 + k); g <- grid[k, ]; M <- matrix(NA_real_, 500, 8); for (b in 1:500) { a <- gen(g$np, delta = g$delta, s2pr = g$s2pr); M[b, ] <- c(est2(a, Inf), est2(a, 2)) }; M }
  res <- parallel::mclapply(seq_len(nrow(grid)), one, mc.cores = 2)
  t3 <- do.call(rbind, lapply(seq_len(nrow(grid)), function(k) data.frame(grid[k, ], rel_r = mean(res[[k]][, 1]), abs_r = mean(res[[k]][, 2]), rel_f = mean(res[[k]][, 5]), abs_f = mean(res[[k]][, 6]), sd_rel_r = sd(res[[k]][, 1]), sd_rel_f = sd(res[[k]][, 5]))))
  print(format(t3, digits = 3), row.names = FALSE); write.csv(t3, file.path(out, "table3.csv"), row.names = FALSE)
  sec("Section 5.4, Table 4 (bootstrap coverage)")
  for (cf in list(c(1, .5, 1.2, 30, 6), c(1, .5, 1.2, 50, 10), c(1, .5, 1.2, 100, 20), c(1, .1, .5, 50, 10), c(1, 1, 3, 50, 10)))
    system2("Rscript", c("validation/simulation_extended.R", "A", cf, 300, 150))
}
cat("\nDone.\n")
