# Shared launcher (macOS / Windows / Linux). Called by Run-GTLab.command (macOS) and Run-GTLab.bat (Windows)
lib <- Sys.getenv("R_LIBS_USER")
if (nzchar(lib)) { dir.create(lib, recursive = TRUE, showWarnings = FALSE); .libPaths(c(lib, .libPaths())) }
if (!requireNamespace("shiny", quietly = TRUE)) install.packages("shiny", repos = "https://cloud.r-project.org")
shiny::runApp(".", launch.browser = !nzchar(Sys.getenv("GTLAB_NOBROWSER")))
