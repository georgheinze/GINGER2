## GINGER2 launcher: starts the app locally and opens it in the default browser.
## Called by GINGER2.bat (Windows), GINGER2.command (macOS) or GINGER2.sh (Linux),
## or directly:  Rscript launch_GINGER2.R
## The app stops automatically when its browser tab is closed.

## locate the app folder (../app relative to this script)
file_arg <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
here <- if (length(file_arg)) dirname(normalizePath(file_arg[1])) else getwd()
app_dir <- normalizePath(file.path(here, "..", "app"), mustWork = FALSE)
if (!file.exists(file.path(app_dir, "ui.R")))
  stop("GINGER2 app folder not found at ", app_dir,
       ". Keep the folders 'app' and 'launcher' side by side.")

## install missing packages (first start only) into the user library
pkgs <- c("shiny", "rclipboard", "shinyjs", "shinyWidgets", "mvtnorm")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  lib <- Sys.getenv("R_LIBS_USER")
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  .libPaths(c(lib, .libPaths()))
  message("GINGER2: installing required R packages (first start only): ",
          paste(missing, collapse = ", "))
  install.packages(missing, lib = lib, repos = "https://cloud.r-project.org")
  still <- missing[!vapply(missing, requireNamespace, logical(1), quietly = TRUE)]
  if (length(still))
    stop("Could not install: ", paste(still, collapse = ", "),
         ". Please check the internet connection or install them in R with install.packages().")
}

options(GINGER2.local = TRUE)   # server.R: stop R when the browser tab is closed
message("GINGER2 is starting. Close the browser tab to quit.")
shiny::runApp(app_dir, port = httpuv::randomPort(), launch.browser = TRUE, quiet = TRUE)
