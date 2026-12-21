library(shiny)
library(rclipboard)
library(shinyjs)
library(shinyWidgets)
library(mvtnorm)     # design assistant: maximum-t critical values

## GINGER2: power and sample size are computed from closed-form expressions
## (noncentral t with Tukey / Dunnett / Bonferroni critical values); the
## pre-simulated lookup table of GINGER 1.x is no longer needed.
source("power_functions.R")
source("statements.R")         # helpers for the generated statements
source("design_functions.R")   # design assistant: contrasts, max-t critical values
source("design_assistant.R")   # design assistant: tab UI and server module
source("qmd_export.R")         # design assistant: analysis notebook and data template
source("precision_functions.R")   # Precision tab: sample size for estimation
source("precision.R")             # Precision tab: UI and server module
source("precision_export.R")      # Precision tab: notebooks

methods.num <- c("Tukey", "Dunnett", "Bonferroni", "None")
groups.num <- 2:20
strata.num <- 2:10   # comparisons of treatment effects: k = 2 * strata groups
no.num <- 1:5
runs.num <- 1:3

# GINGER2: Guidance IN sample size for designing multiGroup ExpeRiments, Version 2

tab_files <- list.files(path = "files", full.names = T, recursive = T)
order <- c(2,3,4,5,6,7,1)
suppressMessages(lapply(tab_files[order], source))
