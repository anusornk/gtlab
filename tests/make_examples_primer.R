# Simulated teaching examples for the design types treated in Shavelson & Webb (1991),
# "Generalizability Theory: A Primer".  ALL DATA ARE SIMULATED (fixed seeds) -- they follow the
# designs of the book, NOT its published data or numbers.   Usage: Rscript tests/make_examples_primer.R
source("R/gtheory.R"); source("R/helpers.R")
vec <- function(arr) as.vector(aperm(arr, rev(seq_along(dim(arr)))))
mk <- function(dir, title, design, meas, arr, lambda = NA, opt = "", gfac = "", means = "", note = "") {
  p <- file.path("examples", dir); dir.create(p, showWarnings = FALSE, recursive = TRUE)
  writeLines(as.character(vec(arr)), file.path(p, "data.txt"))
  writeLines(c(paste0("title=", title), paste0("design=", gsub("\n", "|", design)), paste0("meas=", meas),
               paste0("lambda=", ifelse(is.na(lambda), "", lambda)), paste0("opt=", gsub("\n", "|", opt)),
               paste0("gfac=", gfac), paste0("means=", means), paste0("note=", note)), file.path(p, "setup.txt"))
  fac <- .gt_parse_design_text(design); an <- gt_analyze(fac, arr = arr)
  ms <- strsplit(means, ",")[[1]]; ms <- ms[nzchar(ms)]
  writeLines(gt_report(title, fac, gt_parse_measurement(meas, fac), an, TRUE, TRUE,
             if (is.na(lambda)) NULL else lambda, opt, strsplit(gfac, "")[[1]],
             lapply(ms, function(x) strsplit(trimws(x), "")[[1]])), file.path(p, "report.txt"))
}
sc <- function(x) pmin(7, pmax(1, round(x)))          # 1-7 rating scale
tag <- "SIMULATED data (seed fixed) in the style of Shavelson & Webb (1991), not their published data."
## 09 / 10: crossed p x i x o (self-concept items on two occasions)
set.seed(91); np <- 20; ni <- 6; no <- 2
p <- rnorm(np, 0, 1.0); i <- rnorm(ni, 0, .5); o <- rnorm(no, 0, .25)
pi <- matrix(rnorm(np * ni, 0, .5), np); po <- matrix(rnorm(np * no, 0, .4), np); io <- matrix(rnorm(ni * no, 0, .2), ni)
Y <- array(0, c(np, ni, no))
for (a in 1:np) for (b in 1:ni) for (c in 1:no) Y[a, b, c] <- sc(4.5 + p[a] + i[b] + o[c] + pi[a, b] + po[a, c] + io[b, c] + rnorm(1, 0, .8))
mk("09_Primer-style_PxIxO_random", "Primer-style (simulated): p x i x o, Items and Occasions random",
   "Persons;P;20;INF\nItems;I;6;INF\nOccasions;O;2;INF", "P/IO", Y, NA,
   "I=6, O=2\nI=10, O=2\nI=6, O=4\nI=10, O=4\nI=20, O=3", "", "P,I,O", tag)
mk("10_Primer-style_PxIxO_O-fixed", "Primer-style (simulated): p x i x o, Occasions fixed (2 of 2)",
   "Persons;P;20;INF\nItems;I;6;INF\nOccasions;O;2;2", "P/IO", Y, NA, "I=6\nI=10\nI=20", "", "", paste(tag, "Same data as 09; occasions treated as fixed."))
## 11: nested p x (i:o) -- different items on each occasion
set.seed(92); np <- 20; no <- 2; ni <- 5
p <- rnorm(np, 0, 1); o <- rnorm(no, 0, .3); io <- matrix(rnorm(no * ni, 0, .6), no); po <- matrix(rnorm(np * no, 0, .45), np)
Z <- array(0, c(np, no, ni))
for (a in 1:np) for (b in 1:no) for (c in 1:ni) Z[a, b, c] <- sc(4.5 + p[a] + o[b] + io[b, c] + po[a, b] + rnorm(1, 0, .9))
mk("11_Primer-style_Px(I-in-O)", "Primer-style (simulated): p x (i:o), different items on each occasion",
   "Persons;P;20;INF\nOccasions;O;2;INF\nItems;I:O;5;INF", "P/OI", Z, NA, "O=2, I=5\nO=2, I=10\nO=4, I=5", "", "P,O", tag)
## 12: differentiation facet nested -- persons within schools, crossed with items
set.seed(93); ns <- 8; np <- 6; ni <- 5
s <- rnorm(ns, 0, .6); ps <- matrix(rnorm(ns * np, 0, 1), ns); it <- rnorm(ni, 0, .5); si <- matrix(rnorm(ns * ni, 0, .25), ns)
W <- array(0, c(ns, np, ni))
for (a in 1:ns) for (b in 1:np) for (c in 1:ni) W[a, b, c] <- sc(4.5 + s[a] + ps[a, b] + it[c] + si[a, c] + rnorm(1, 0, .9))
mk("12_Primer-style_(P-in-S)xI_schools", "Primer-style (simulated): (p:s) x i, differentiating schools and persons",
   "Schools;S;8;INF\nPersons;P:S;6;INF\nItems;I;5;INF", "SP/I", W, NA, "I=5\nI=10\nI=20", "", "S", paste(tag, "Try also the measurement design S/PI to differentiate schools only."))
cat("done\n")
