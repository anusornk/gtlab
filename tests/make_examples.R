# Regenerates examples/ from Brennan's (2001) data as packaged in the CRAN
# package 'gtheory' (Brennan.3.2 = synthetic data set no. 4; Rajaratnam.2).
# Usage: Rscript tests/make_examples.R <Brennan.3.2.RData> <Rajaratnam.2.RData>
args <- commandArgs(TRUE); source("R/gtheory.R"); source("R/helpers.R")
load(args[1]); load(args[2])
vec <- function(arr) as.vector(aperm(arr, rev(seq_along(dim(arr)))))
mk <- function(dir, title, design, meas, arr, lambda = NA, opt = "", gfac = "", means = "", note = "") {
  p <- file.path("examples", dir); dir.create(p, showWarnings = FALSE, recursive = TRUE)
  writeLines(as.character(vec(arr)), file.path(p, "data.txt"))
  writeLines(c(paste0("title=", title), paste0("design=", gsub("\n", "|", design)), paste0("meas=", meas),
               paste0("lambda=", ifelse(is.na(lambda), "", lambda)), paste0("opt=", gsub("\n", "|", opt)),
               paste0("gfac=", gfac), paste0("means=", means), paste0("note=", note)), file.path(p, "setup.txt"))
  fac <- .gt_parse_design_text(design); an <- gt_analyze(fac, arr = arr)
  writeLines(gt_report(title, fac, gt_parse_measurement(meas, fac), an, TRUE, TRUE,
             if (is.na(lambda)) NULL else lambda, opt, strsplit(gfac, "")[[1]],
             lapply(strsplit(means, ",")[[1]][nzchar(strsplit(means, ",")[[1]])], function(x) strsplit(trimws(x), "")[[1]])),
             file.path(p, "report.txt"))
}
src <- "Brennan (2001) synthetic data set no. 4, Table 3.2"
b <- Brennan.3.2; b$r <- ((as.integer(as.character(b$Rater)) - 1) %% 4) + 1
A <- array(NA_real_, c(10, 3, 4)); A[cbind(as.integer(b$Person), as.integer(b$Task), b$r)] <- b$Score
optT <- "R=2\nR=3\nR=4\nR=5\nR=6"
mk("01_Brennan4_Px(R-in-T)_T-fixed", "Brennan synthetic 4: Px(R:T), Tasks fixed",
   "Persons;P;10;INF\nTasks;T;3;3\nRaters;R:T;4;INF", "P/TR", A, 4, optT, "T", "P,T",
   paste(src, "- guide checks: Phi=0.723; 5 raters rel=0.806; 6 raters abs=0.797; Phi(lambda=4)=0.811"))
mk("02_Brennan4_Px(R-in-T)_T-random", "Brennan synthetic 4: Px(R:T), Tasks random",
   "Persons;P;10;INF\nTasks;T;3;INF\nRaters;R:T;4;INF", "P/TR", A, NA,
   "T=3, R=4\nT=3, R=3\nT=4, R=3\nT=5, R=2\nT=6, R=2", "T", "",
   paste(src, "- guide: option with 6 tasks x 2 raters gives the highest coefficients"))
mk("03_Brennan4_Px(R-in-T)_differentiate-tasks", "Brennan synthetic 4: Px(R:T), differentiating Tasks (T/PR)",
   "Persons;P;10;INF\nTasks;T;3;3\nRaters;R:T;4;INF", "T/PR", A, NA, "", "", "T", paste(src, "- objects of measurement = tasks"))
Apt <- apply(A, c(1, 2), mean)   # average of the 4 raters of each task
mk("04_Brennan4_derived_PxT", "Brennan synthetic 4 collapsed over raters: PxT (Tasks random)",
   "Persons;P;10;INF\nTasks;T;3;INF", "P/T", Apt, NA, "T=3\nT=6\nT=9", "T", "P,T",
   paste(src, "- DERIVED: each score is the mean of the 4 raters of the task"))
mk("05_Brennan4_task1_PxR", "Brennan synthetic 4, Task 1 only: PxR (Raters random)",
   "Persons;P;10;INF\nRaters;R;4;INF", "P/R", A[, 1, ], NA, "R=2\nR=4\nR=8", "R", "P",
   paste(src, "- subset: the 4 raters of Task 1 rated all 10 persons"))
r <- Rajaratnam.2; B <- array(NA_real_, c(8, 3, 4)); B[cbind(as.integer(r$Person), as.integer(r$Subtest), as.integer(r$Item))] <- r$Score
# Rajaratnam's data are unbalanced (subtests have 2, 4 and 2 items) and EduG needs balance:
# use the first 2 items of every subtest (p x (i:h), 8 x 3 x 2) and, separately, Subtest 2 alone (p x i, 8 x 4).
B2 <- B[, , 1:2]
src2 <- "Rajaratnam, in Cronbach et al. (1972) / Brennan (2001): 8 persons, 3 subtests; balanced subset = first 2 items of each subtest"
mk("06_Rajaratnam_Px(I-in-H)_H-fixed", "Rajaratnam (balanced subset): Px(I:H), Subtests fixed",
   "Persons;P;8;INF\nSubtests;H;3;3\nItems;I:H;2;INF", "P/HI", B2, NA, "I=2\nI=4\nI=8", "H", "P,H", src2)
mk("07_Rajaratnam_Px(I-in-H)_H-random", "Rajaratnam (balanced subset): Px(I:H), Subtests random",
   "Persons;P;8;INF\nSubtests;H;3;INF\nItems;I:H;2;INF", "P/HI", B2, NA, "H=3, I=2\nH=6, I=1\nH=3, I=4", "", "", src2)
mk("08_Rajaratnam_subtest2_PxI", "Rajaratnam, Subtest 2 only: PxI (4 items)",
   "Persons;P;8;INF\nItems;I;4;INF", "P/I", B[, 2, ], NA, "I=4\nI=8\nI=16", "I", "P,I", "Rajaratnam data, Subtest 2 (the only subtest with 4 items)")
