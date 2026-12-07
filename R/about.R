# Branding, credits and APA 7th-edition reference list (single source for the app and REFERENCES.md)
APP_NAME    <- "GTLab"
APP_FULL    <- "GTLab: A Generalizability Theory Workbench for Mac"
APP_AUTHOR  <- "Asst. Prof. Anusorn Koedsri"
APP_VERSION <- "0.1.0"
APP_DESC    <- "Re-implementation EduG software from the published method (EduG User Guide, Cardinet-Tourneur, Brennan)."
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
refs_plain <- function() vapply(APP_REFS, function(r) paste0(r[[1]], r[[2]], r[[3]]), "")
refs_html <- function() lapply(APP_REFS, function(r)
  shiny::tags$p(style = "padding-left:2em; text-indent:-2em; margin-bottom:6px;", r[[1]], shiny::tags$em(r[[2]]), r[[3]]))

citation_text <- function() paste0(
  "Koedsri, A. (2026). ", APP_FULL, " (Version ", APP_VERSION, ") [Computer software].")

report_footer <- function() paste(c("", strrep("-", 70),
  paste0(APP_FULL, " | Version ", APP_VERSION), paste0("Author: ", APP_AUTHOR), APP_DESC,
  "", "References (APA 7th edition)", refs_plain()), collapse = "\n")
