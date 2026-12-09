# Real-data examples 13 and 14, taken from the R package immer (Robitzsch & Steinfeld; GPL >= 2).
# Usage from the GTLab folder:  Rscript tests/make_examples_real.R [folder with data.immer03.rda and data.immer09.rda]
# Without the folder argument the datasets are read from an installed immer package.
source("R/gtheory.R"); source("R/helpers.R"); source("R/agreement.R")
a <- commandArgs(TRUE)
get_data <- function(nm) {
  if (length(a)) { e <- new.env(); load(file.path(a[1], paste0(nm, ".rda")), envir = e); return(get(nm, envir = e)) }
  e <- new.env(); utils::data(list = nm, package = "immer", envir = e); get(nm, envir = e) }
vec <- function(arr) as.vector(aperm(arr, rev(seq_along(dim(arr)))))
mk <- function(dir, title, design, meas, arr, opt = "", note = "") {
  p <- file.path("examples", dir); dir.create(p, showWarnings = FALSE, recursive = TRUE)
  writeLines(ifelse(is.na(vec(arr)), "NA", as.character(vec(arr))), file.path(p, "data.txt"))
  writeLines(c(paste0("title=", title), paste0("design=", gsub("\n", "|", design)), paste0("meas=", meas), "lambda=",
               paste0("opt=", gsub("\n", "|", opt)), "gfac=", "means=", paste0("note=", note)), file.path(p, "setup.txt"))
  fac <- .gt_parse_design_text(design); an <- gt_analyze(fac, arr = arr)
  writeLines(gt_report(title, fac, gt_parse_measurement(meas, fac), an, TRUE, TRUE, NULL, opt, character(0), list()), file.path(p, "report.txt"))
}
## 13: essays scored by all 44 raters on four criteria (the fully crossed subset of data.immer03)
d <- get_data("data.immer03"); tb <- table(d$idstud); full <- as.integer(names(tb)[tb == length(unique(d$rater))])
s <- d[d$idstud %in% full, ]; st <- sort(unique(s$idstud)); ra <- sort(unique(as.character(s$rater)))
A <- array(NA, c(length(st), length(ra), 4))
for (k in 1:4) A[cbind(match(s$idstud, st), match(as.character(s$rater), ra), k)] <- s[[paste0("b", k)]]
stopifnot(!anyNA(A))
mk("13_Real_essays_PxRxC_criteria-fixed", "Real data: 32 essays x 44 raters x 4 criteria (criteria fixed)",
   sprintf("Essays;P;%d;INF\nRaters;R;%d;INF\nCriteria;C;4;4", dim(A)[1], dim(A)[2]), "P/RC", A, "R=1\nR=2\nR=3\nR=5",
   "REAL data: the 32 essays that all 44 raters scored on four criteria (0-3) in data.immer03 of the R package immer (Robitzsch & Steinfeld; GPL >= 2).")
## 14: reviewer scores for conference papers, 2-4 of 20 reviewers per paper (data.immer09; Kuhlisch et al., 2016)
v <- get_data("data.immer09"); pp <- sort(unique(v$idpaper)); rr <- sort(unique(v$idreviewer))
M <- matrix(NA, length(pp), length(rr)); M[cbind(match(v$idpaper, pp), match(v$idreviewer, rr))] <- v$score
mk("14_Real_reviews_PxR_sparse", "Real data: 57 papers, 2-4 of 20 reviewers each (sparse)",
   sprintf("Papers;P;%d;INF\nReviewers;R;%d;INF", nrow(M), ncol(M)), "P/R", M, "R=2\nR=3\nR=4",
   "REAL data: reviewer scores (1-7) for conference papers, data.immer09 of the R package immer (Robitzsch & Steinfeld; GPL >= 2); source Kuhlisch et al. (2016), Metrika 79, 37-57. Tick 'Some scores are missing'.")
cat("examples 13 and 14 written\n")
