# Branding, credits and APA 7th-edition reference list (single source for the app and REFERENCES.md)
APP_NAME    <- "GTLab"
APP_FULL    <- "GTLab: A Generalizability Theory Toolkit and Shiny Application in R"
APP_TITLE_APA <- "GTLab: A generalizability theory toolkit and Shiny application in R"
APP_AUTHOR  <- "Asst. Prof. Anusorn Koedsri (ORCID: https://orcid.org/0000-0002-1772-5433)"
APP_AFFIL   <- "Office of Registration, Records and Evaluation, Sukhothai Thammathirat Open University (STOU), Nonthaburi, Thailand"
APP_VERSION <- "0.4.0"
APP_DESC    <- "Re-implementation EduG software from the published method (EduG User Guide, Cardinet-Tourneur, Brennan)."
APP_LICENSE <- c(
  "Copyright \u00a9 2026 Anusorn Koedsri.",
  "GTLab is free software: you can redistribute it and/or modify it under the terms of the GNU General Public License, version 3 or (at your option) any later version: https://www.gnu.org/licenses/gpl-3.0.html",
  "You may use, study, share and change GTLab, including for teaching and research, as long as copies and modified versions keep the copyright and licence notices and are distributed under the same licence with their source code. Please cite GTLab when you use it (see 'How to cite').",
  "GTLab is provided \"as is\", without warranty of any kind. Third-party components (R, shiny) remain under their own licences, and example data sets derived from Brennan (2001) and Rajaratnam et al. keep their original terms.")
APP_NOTE    <- "GTLab is an independent re-implementation written from published methods. It uses no code from the original EduG program and is not affiliated with the authors or distributors of EduG."

# Each entry: plain text (APA 7) ; the part to italicise
APP_REFS <- list(
  list("Brennan, R. L. (2001). ", "Generalizability theory", ". Springer."),
  list("Brennan, R. L., & Kane, M. T. (1977). An index of dependability for mastery tests. ", "Journal of Educational Measurement, 14", "(4), 277–289."),
  list("Cardinet, J., Johnson, S., & Pini, G. (2010). ", "Applying generalizability theory using EduG", ". Routledge."),
  list("Cardinet, J., & Tourneur, Y. (1985). ", "Assurer la mesure", ". Peter Lang."),
  list("Cardinet, J., Tourneur, Y., & Allal, L. (1976). The symmetry of generalizability theory: Applications to educational measurement. ", "Journal of Educational Measurement, 13", "(2), 119–135."),
  list("Cronbach, L. J., Gleser, G. C., Nanda, H., & Rajaratnam, N. (1972). ", "The dependability of behavioral measurements: Theory of generalizability for scores and profiles", ". Wiley."),
  list("Livingston, S. A. (1972). Criterion-referenced applications of classical test theory. ", "Journal of Educational Measurement, 9", "(1), 13–26."),
  list("Moore, C. T. (2016). ", "gtheory: Apply generalizability theory with R", " (R package version 0.1.2) [Computer software]. The Comprehensive R Archive Network."),
  list("Shavelson, R. J., & Webb, N. M. (1991). ", "Generalizability theory: A primer", ". SAGE Publications."),
  list("Swiss Society for Research in Education Working Group, Edumetrics. (2010). ", "EduG user guide", ". Institut de recherche et de documentation p\u00e9dagogique (IRDP).")
)
.gt_refs_plain <- function() vapply(APP_REFS, function(r) paste0(r[[1]], r[[2]], r[[3]]), "")
.gt_refs_html <- function() lapply(APP_REFS, function(r)
  shiny::tags$p(style = "padding-left:2em; text-indent:-2em; margin-bottom:6px;", r[[1]], shiny::tags$em(r[[2]]), r[[3]]))

gt_citation <- function() paste0(
  "Koedsri, A. (2026). ", APP_TITLE_APA, " (Version ", APP_VERSION, ") [Computer software]. Sukhothai Thammathirat Open University.")

.gt_report_footer <- function() paste(c("", strrep("-", 70),
  paste0(APP_FULL, " | Version ", APP_VERSION), paste0("Author: ", APP_AUTHOR), APP_AFFIL, APP_DESC,
  "", APP_LICENSE, "", paste0("How to cite: ", gt_citation()),
  "", "References (APA 7th edition)", .gt_refs_plain()), collapse = "\n")

# Deprecated names (before 0.4.0)
citation_text <- function(...) .gt_deprecated("citation_text", "gt_citation", ...)
