# GTLab cross-program comparison -- step 3: run GTLab, lme4 and gtheory-app, read the output of
# GENOVA, urGENOVA and GeneralizIT, and compare every number with GTLab.
# Run from the GTLab folder after steps 1 and 2:
#   Rscript validation/programs/03_compare.R [folder of gtheory-app 1.0.0]
# Writes validation/programs/output/comparison.csv (one row per compared value) and
# validation/programs/output/comparison_summary.md (largest absolute difference per data set and program).
# lme4 must be installed; gtheory-app is optional (Collares 2026, doi:10.5281/zenodo.20149608).

for (f in c("gtheory", "helpers")) source(file.path("R", paste0(f, ".R")), encoding = "UTF-8")
base <- file.path("validation", "programs"); outd <- file.path(base, "output")
ds <- readRDS(file.path(base, "datasets.rds"))
app_dir <- commandArgs(TRUE)[1]
have_app <- !is.na(app_dir) && file.exists(file.path(app_dir, "R", "vc_estimation.R"))
if (have_app) {
  app <- new.env()
  for (f in c("design_helpers", "vc_estimation", "g_coefficients")) sys.source(file.path(app_dir, "R", paste0(f, ".R")), envir = app)
}
suppressPackageStartupMessages(library(lme4))

# A source is identified by the set of facet letters it involves (its own and its nesting facets);
# GeneralizIT writes "p x (r:t)", GENOVA "PR:T", urGENOVA "pr:t", gtheory-app "p:r:t".
key <- function(x) vapply(x, function(s) paste(sort(unique(strsplit(toupper(gsub("[^A-Za-z]", "", gsub("\\sx\\s", " ", s))), "")[[1]])), collapse = ""), "")
res <- list()
add <- function(dataset, quantity, source, program, value, gtlab)
  res[[length(res) + 1]] <<- data.frame(dataset = dataset, quantity = quantity, source = source, program = program,
                                        value = value, gtlab = gtlab, stringsAsFactors = FALSE)
add_vc <- function(d, quantity, program, ext, gt) {        # ext: named vector (any naming); gt: GTLab named vector
  ke <- key(names(ext)); kg <- key(names(gt))
  for (j in seq_along(gt)) { i <- match(kg[j], ke); if (!is.na(i)) add(d$id, quantity, names(gt)[j], program, unname(ext[i]), unname(gt[j])) }
}

# ---- readers for the external programs ------------------------------------------------------
read_genova <- function(id) {
  f <- file.path(outd, paste0(id, "_genova.out")); if (!file.exists(f)) return(NULL)
  L <- readLines(f, warn = FALSE)
  a <- grep("EQUATIONS", L)[1]; b <- grep("EXPECTED MEAN SQUARE EQUATIONS", L)[1]
  m <- regmatches(L[a:b], regexec("^\\s+([A-Z:]+)\\s+\\d+\\s+(-?[0-9.]+)\\s+(-?[0-9.]+)\\s+[0-9.]+\\s*$", L[a:b]))
  m <- m[lengths(m) == 4]
  # "USING ALGORITHM" column = the analysis-of-variance estimates; GENOVA prints negative estimates
  # as (0.0), and those rows are not read.
  vc <- setNames(as.numeric(sapply(m, `[`, 3)), sapply(m, `[`, 2))
  g <- as.numeric(sub(".*COEFFICIENT =\\s*(-?[0-9.]+).*", "\\1", grep("GENERALIZABILITY COEFFICIENT =", L, value = TRUE)[1]))
  p <- as.numeric(sub(".*PHI =\\s*(-?[0-9.]+).*", "\\1", grep(" PHI =", L, value = TRUE)[1]))
  list(vc = vc, rel = g, abs = p)
}
read_urgenova <- function(id) {
  f <- file.path(outd, paste0(id, "_urgenova.out")); if (!file.exists(f)) return(NULL)
  L <- readLines(f, warn = FALSE)
  a <- grep("^Effect\\s+df\\s+T\\s+SS\\s+MS\\s+VC", L)[1]; b <- grep("^Mean\\s", L); b <- b[b > a][1]
  m <- regmatches(L[(a + 2):(b - 2)], regexec("^([a-z:]+)\\s+\\d+(\\s+-?[0-9.]+){3}\\s+(-?[0-9.]+)\\s*$", L[(a + 2):(b - 2)]))
  m <- m[lengths(m) > 0]
  setNames(as.numeric(sapply(m, `[`, 4)), sapply(m, `[`, 2))
}
gz <- if (file.exists(file.path(outd, "generalizit.csv"))) utils::read.csv(file.path(outd, "generalizit.csv"), stringsAsFactors = FALSE) else NULL

# ---- data frames for lme4 and gtheory-app ---------------------------------------------------
long <- function(d) {
  fac <- d$fac; g <- expand.grid(lapply(fac$n, seq_len)); names(g) <- tolower(fac$letter)
  g$y <- d$y[as.matrix(g)]; g <- g[!is.na(g$y), ]
  for (k in names(g)[names(g) != "y"]) g[[k]] <- factor(g[[k]])
  g
}
lme4_fit <- function(d, an) {
  g <- long(d); srcs <- an$srcs; ns <- length(srcs)
  terms <- character(0)
  for (s in srcs[-ns]) {                      # the highest-order source is the residual
    v <- paste0("f_", tolower(gsub(":", "_", s$name)))
    g[[v]] <- interaction(g[tolower(s$K)], drop = TRUE); terms <- c(terms, sprintf("(1 | %s)", v))
  }
  fit <- lmer(as.formula(paste("y ~ 1 +", paste(terms, collapse = " + "))), data = g, REML = TRUE,
              control = lmerControl(check.nobs.vs.nlev = "ignore", check.nobs.vs.nRE = "ignore", calc.derivs = FALSE,
                                    optimizer = "bobyqa", optCtrl = list(maxfun = 1e5)))
  vc <- as.data.frame(VarCorr(fit))
  out <- setNames(vc$vcov, ifelse(vc$grp == "Residual", srcs[[ns]]$name, toupper(gsub("_", ":", sub("^f_", "", vc$grp)))))
  list(vc = out, loglik = as.numeric(logLik(fit)))
}
app_design <- function(d) {
  fac <- d$fac
  data.frame(column = tolower(fac$letter), facet = tolower(fac$letter), n_levels = fac$n,
             universe = ifelse(is.finite(fac$N), "fixed", "random"), n_universe = fac$N,
             nested_in = sapply(fac$nest, function(x) if (length(x)) tolower(paste(x, collapse = ",")) else NA_character_),
             stringsAsFactors = FALSE)
}

# ---- run ------------------------------------------------------------------------------------
for (d in ds) {
  fac <- d$fac; md <- gt_parse_measurement(d$meas, fac)
  all_random <- all(!is.finite(fac$N)); complete <- !anyNA(d$y)
  objL <- strsplit(sub("/.*$", "", d$meas), "")[[1]]; insL <- setdiff(fac$letter, objL)
  if (complete) {
    an <- gt_analyze(fac, arr = d$y); gs <- gt_gstudy(an, md)
    gv <- setNames(an$rand, names(an$srcs))
    G <- read_genova(d$id)
    if (!is.null(G)) {
      add_vc(d, "VC, ANOVA (random)", "GENOVA 3.1", G$vc, gv)
      if (length(objL) == 1) {   # GENOVA takes one object of measurement, so "SP/I" is not comparable
      add(d$id, "Coef. relative", "", "GENOVA 3.1", G$rel, gs$coef_rel)
      add(d$id, "Coef. absolute", "", "GENOVA 3.1", G$abs, gs$coef_abs) }
    }
    U <- read_urgenova(d$id); if (!is.null(U)) add_vc(d, "VC, ANOVA (random)", "urGENOVA 2.1", U, gv)
    if (!is.null(gz)) {
      z <- gz[gz$dataset == d$id, ]
      v <- z[z$quantity == "vc", ]; if (nrow(v)) add_vc(d, "VC, ANOVA (random)", "GeneralizIT 0.1.2", setNames(v$value, v$source), gv)
      if (any(z$quantity == "coef_rel")) {
        add(d$id, "Coef. relative", "", "GeneralizIT 0.1.2", z$value[z$quantity == "coef_rel"], gs$coef_rel)
        add(d$id, "Coef. absolute", "", "GeneralizIT 0.1.2", z$value[z$quantity == "coef_abs"], gs$coef_abs)
      }
    }
    if (have_app) {
      a <- app$estimate_vc_anova(long(d), app_design(d), "y")$components
      add_vc(d, "VC, ANOVA (random)", "gtheory-app 1.0.0", setNames(a$Random, a$id), gv)
      if (!all_random) {
        add_vc(d, "VC, mixed model", "gtheory-app 1.0.0", setNames(a$Mixed, a$id), setNames(an$mixed, names(an$srcs)))
        add_vc(d, "VC, corrected", "gtheory-app 1.0.0", setNames(a$Corrected, a$id), setNames(an$corr, names(an$srcs)))
      }
      vt <- a; vt$variance <- vt$Mixed
      gc <- app$compute_g_coefficients(vt, app_design(d), tolower(objL), tolower(insL))
      add(d$id, "Coef. relative", "", "gtheory-app 1.0.0", gc$G_relative, gs$coef_rel)
      add(d$id, "Coef. absolute", "", "gtheory-app 1.0.0", gc$Phi, gs$coef_abs)
    }
  } else {
    # incomplete data: Henderson's Method 1 and REML
    h <- gt_analyze(fac, arr = d$y, missing = "henderson"); hv <- setNames(h$rand, names(h$srcs))
    U <- read_urgenova(d$id); if (!is.null(U)) add_vc(d, "VC, Henderson Method 1", "urGENOVA 2.1", U, hv)
    if (!is.null(gz)) { v <- gz[gz$dataset == d$id & gz$quantity == "vc", ]
      if (nrow(v)) add_vc(d, "VC, Henderson Method 1", "GeneralizIT 0.1.2", setNames(v$value, v$source), hv) }
  }
  if (all_random) {
    r <- gt_reml(fac, d$y); rv <- setNames(r$rand, names(r$srcs))
    L4 <- lme4_fit(d, r)
    add_vc(d, "VC, REML", "lme4 1.1-35", L4$vc, rv)
    add(d$id, "REML log-likelihood", "", "lme4 1.1-35", L4$loglik, NA)
    if (have_app && !complete) {
      a <- app$estimate_vc_reml(long(d), app_design(d), "y")
      # gtheory-app fits the model with lme4; its own table is compared separately because, with one
      # score per cell, version 1.0.0 counts data with empty cells as balanced and replaces the REML
      # values by balanced-data formulas (is_balanced() ignores empty cells).
      vcm <- as.data.frame(lme4::VarCorr(a$model))
      fitted <- setNames(vcm$vcov, ifelse(vcm$grp == "Residual", r$srcs[[length(r$srcs)]]$name, vcm$grp))
      add_vc(d, "VC, REML (lme4 fit inside gtheory-app)", "gtheory-app 1.0.0", fitted, rv)
      add_vc(d, "VC, REML (table printed by gtheory-app)", "gtheory-app 1.0.0", setNames(a$components$variance, a$components$id), rv)
      # coefficients for the planned numbers of levels, from the REML components of the lme4 fit
      gd <- gt_dstudy(r, md, n = setNames(fac$n, fac$letter)[insL])
      vt <- data.frame(id = tolower(gsub(":", ":", names(fitted))), variance = unname(fitted), stringsAsFactors = FALSE)
      vt$id <- vapply(vt$id, function(z) { k <- key(z); i <- match(k, key(a$components$id)); if (is.na(i)) z else a$components$id[i] }, "")
      gc <- app$compute_g_coefficients(vt, app_design(d), tolower(objL), tolower(insL))
      add(d$id, "Coef. relative (REML, planned n)", "", "gtheory-app 1.0.0", gc$G_relative, gd$coef_rel)
      add(d$id, "Coef. absolute (REML, planned n)", "", "gtheory-app 1.0.0", gc$Phi, gd$coef_abs)
    }
  }
}
res <- do.call(rbind, res)
res$diff <- res$value - res$gtlab
utils::write.csv(res, file.path(outd, "comparison.csv"), row.names = FALSE)

# ---- summary --------------------------------------------------------------------------------
cmp <- res[!is.na(res$gtlab), ]
cmp$absdiff <- abs(cmp$diff)
s <- aggregate(absdiff ~ dataset + quantity + program, data = cmp, FUN = max); names(s)[4] <- "maxdiff"
s$n <- aggregate(diff ~ dataset + quantity + program, data = cmp, FUN = length)$diff
s <- s[order(match(s$dataset, names(ds)), s$quantity, s$program), ]
md_lines <- c("| Data set | Quantity | Program | Values | Largest absolute difference from GTLab |", "|---|---|---|---|---|",
              sprintf("| %s | %s | %s | %d | %s |", s$dataset, s$quantity, s$program, s$n, formatC(s$maxdiff, format = "e", digits = 1)))
writeLines(md_lines, file.path(outd, "comparison_summary.md"))
cat(md_lines, sep = "\n")
cat(sprintf("\n%d values compared; largest absolute difference by quantity:\n", nrow(cmp)))
print(aggregate(absdiff ~ quantity + program, data = cmp, FUN = max))

# ---- condensed table (used in the article) ----------------------------------------------------
fam <- function(q) ifelse(grepl("^Coef", q), ifelse(grepl("planned", q), "Coefficients from REML components, planned n", "Coefficients (Erho2, Phi)"),
                   ifelse(grepl("printed", q), "REML table printed with empty cells", ifelse(grepl("REML", q), "Variance components, REML",
                   ifelse(grepl("Henderson", q), "Variance components, Henderson's Method 1 (empty cells)",
                   ifelse(grepl("mixed|corrected", q), "Mixed and corrected columns (fixed facets)", "Variance components, ANOVA (complete data)")))))
cmp$family <- fam(cmp$quantity)
k <- aggregate(diff ~ program + family, data = cmp, FUN = length); names(k)[3] <- "values"
k$datasets <- aggregate(dataset ~ program + family, data = cmp, FUN = function(x) length(unique(x)))$dataset
k$maxdiff <- aggregate(absdiff ~ program + family, data = cmp, FUN = max)$absdiff
k <- k[order(k$program, k$family), ]
cond <- c("| Program | Quantity | Data sets | Values | Largest absolute difference |", "|---|---|---|---|---|",
          sprintf("| %s | %s | %d | %d | %s |", k$program, k$family, k$datasets, k$values, formatC(k$maxdiff, format = "e", digits = 1)))
writeLines(cond, file.path(outd, "comparison_condensed.md")); cat("\n"); cat(cond, sep = "\n")
