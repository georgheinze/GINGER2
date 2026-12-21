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

## ---------------------------------------------------------------------------
## Open GINGER2 in an app window (Chrome or Edge without address bar and tabs,
## maximized). Set app_window <- FALSE (or the environment variable
## GINGER2_APP_WINDOW=false) to use the default browser instead.
app_window <- TRUE && !identical(tolower(Sys.getenv("GINGER2_APP_WINDOW")), "false")

find_app_browser <- function() {
  sys <- Sys.info()[["sysname"]]
  home <- path.expand("~")
  cand <- if (sys == "Windows") {
    pf <- Sys.getenv(c("ProgramFiles", "ProgramFiles(x86)", "LOCALAPPDATA"))
    c(file.path(pf, "Google", "Chrome", "Application", "chrome.exe"),
      file.path(pf, "Microsoft", "Edge", "Application", "msedge.exe"))
  } else if (sys == "Darwin") {
    apps <- c("/Applications", file.path(home, "Applications"))
    c(file.path(apps, "Google Chrome.app", "Contents", "MacOS", "Google Chrome"),
      file.path(apps, "Microsoft Edge.app", "Contents", "MacOS", "Microsoft Edge"),
      file.path(apps, "Chromium.app", "Contents", "MacOS", "Chromium"))
  } else {
    Sys.which(c("google-chrome", "google-chrome-stable", "chromium", "chromium-browser",
                "microsoft-edge", "microsoft-edge-stable"))
  }
  cand <- cand[nzchar(cand) & file.exists(cand)]
  if (length(cand)) cand[1] else NULL
}

open_app_window <- function(url) {
  exe <- if (app_window) find_app_browser() else NULL   # system2() quotes the path itself
  if (!is.null(exe)) {
    ok <- tryCatch({
      system2(exe, c(paste0("--app=", url), "--start-maximized", "--new-window"),
              wait = FALSE, stdout = FALSE, stderr = FALSE)
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok) return(invisible(TRUE))
  }
  utils::browseURL(url)   # fallback: default browser
}

options(GINGER2.local = TRUE)   # server.R: stop R when the window (browser tab) is closed
message("GINGER2 is starting. Close the GINGER2 window to quit.")
shiny::runApp(app_dir, port = httpuv::randomPort(), launch.browser = open_app_window, quiet = TRUE)
