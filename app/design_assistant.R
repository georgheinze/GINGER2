## inputs for the source of the standard deviation (Classic GINGER, design assistant, precision)
sd_source_ui <- function(ns = shiny::NS(NULL),
                         help = "The sample size is chosen such that the expected power, i.e., the power averaged over the uncertainty of the SD estimate (chi-squared distribution with number of animals - 1 degrees of freedom), reaches the desired power.") {
  tagList(
    prettyRadioButtons(ns("sd_source"), "Source of the standard deviation:",
                       choices = c("This SD is from a previous large-sample study" = "large",
                                   "This SD is from a pilot experiment" = "pilot"),
                       selected = "large", shape = "round", fill = TRUE),
    conditionalPanel("input.sd_source == 'pilot'", ns = ns,
      fluidRow(
        column(6, numericInput(ns("n_pilot"), "Number of animals in the pilot experiment:", 10, min = 2, step = 1))
      ),
      helpText(help)
    )
  )
}

## text shown below the SD: SD used for the calculation and effect size
sd_info_html <- function(sdp, diff = NULL, label = "Effect size") {
  if (is.character(sdp)) return(HTML(paste0("<p style='color:#a94442'>", sdp, "</p>")))
  es <- if (!is.null(diff) && !is.na(diff)) paste0("<p>", label, ": ", abs(round(diff / sdp$s, 3)), "</p>") else ""
  if (sdp$source != "pilot") return(HTML(es))
  HTML(paste0(es, "<p>Planning by expected power over the uncertainty of the SD (", sdp$df, " degrees of freedom).</p>"))
}

## GINGER2 design assistant: tab "Design assistant"
## Users describe a (full or incomplete) factorial design, collect the comparisons
## of interest in one family, and obtain the sample size per group (cell). If the
## family corresponds to a setting of Classic GINGER, the settings can be
## transferred there.

`%||%` <- function(a, b) if (is.null(a)) b else a

## ---------------------------------------------------------------------------
## helpers

## parse factor names and levels; returns list(factors, error)
parse_factors <- function(names_in, levels_in) {
  nm <- trimws(names_in)
  if (any(nm == "")) return(list(error = "Please give every factor a name."))
  if (any(duplicated(nm))) return(list(error = "Factor names must be different."))
  lv <- lapply(levels_in, function(x) unique(trimws(strsplit(x %||% "", ",")[[1]])))
  lv <- lapply(lv, function(x) x[x != ""])
  if (any(lengths(lv) < 2)) return(list(error = "Every factor needs at least 2 levels, separated by commas."))
  ncell <- prod(lengths(lv))
  if (ncell > 40) return(list(error = paste0("The design has ", ncell, " combinations; at most 40 groups are supported.")))
  list(factors = setNames(lv, nm), error = NULL)
}


## description of a question (for tables and the statement)
question_description <- function(q) {
  within <- if (length(q$within)) paste0(" within each level of ", and_join(q$within)) else ""
  switch(q$type,
    levels = paste0(if (q$pairs == "all") paste0("pairwise comparisons of the levels of ", q$f) else
                      paste0("comparisons of ", and_join(setdiff(q$levels, q$ref)), " with ", q$ref, " (", q$f, ")"),
                    within,
                    if (length(q$averaged)) paste0(", averaged over ", and_join(q$averaged)) else ""),
    interaction = paste0(if (q$pairs == "all") "pairwise comparisons of the effect of " else "comparisons of the effect of ",
                         q$f, " (", and_join(setdiff(q$f_levels, q$ref_f)), " vs ", q$ref_f, ")",
                         if (q$pairs == "all") paste0(" between the levels of ", q$h) else
                           paste0(" in ", and_join(setdiff(q$h_levels, q$ref_h)), " with the effect in ", q$ref_h, " (", q$h, ")"),
                         within,
                         if (length(q$averaged)) paste0(", averaged over ", and_join(q$averaged)) else ""),
    cells = paste0("the comparison of ", q$cell_i, " with ", q$cell_j))
}



## ---------------------------------------------------------------------------
## UI

designUI <- function(id) {
  ns <- NS(id)
  tabPanel("Design assistant", value = "design",
    br(),
    sidebarLayout(
      sidebarPanel(class = "well", width = 6,
        fluidRow(column(12, h4("Design assistant"),
          p("Describe the groups of your experiment as combinations of factor levels, collect all comparisons of interest in one family, and compute the sample size per group. The analysis model is the cell-means model (one mean per group)."))),
        h5(tags$b("1. Factors")),
        fluidRow(column(6, selectInput(ns("n_factors"), "Number of factors:", 1:4, selected = 2))),
        uiOutput(ns("factor_inputs")),
        h5(tags$b("2. Design")),
        radioButtons(ns("design_type"), NULL,
                     c("Full factorial (all combinations of factor levels)" = "full",
                       "Selected combinations only" = "selected")),
        conditionalPanel("input.design_type == 'selected'", ns = ns, uiOutput(ns("cell_select"))),
        h5(tags$b("3. Comparisons (one family)")),
        selectInput(ns("q_type"), "Type of comparison:",
                    c("Compare the levels of a factor" = "levels",
                      "Compare the effect of a factor between levels of another factor (interaction)" = "interaction",
                      "Compare two single groups" = "cells")),
        uiOutput(ns("q_options")),
        fluidRow(
          column(6, numericInput(ns("q_delta"), "Smallest biologically relevant difference for these comparisons:", 3, min = 0)),
          column(6, br(), actionButton(ns("add_q"), "Add to family"), actionButton(ns("clear_q"), "Clear family"))
        ),
        h5(tags$b("4. Analysis and parameters")),
        radioButtons(ns("correction"), "Multiplicity correction for the family:",
                     c("Simultaneous (maximum-t, exact)" = "maxt", "Bonferroni" = "bonferroni", "None" = "none"), inline = TRUE),
        fluidRow(
          column(6,
            prettyCheckbox(ns("sex"), "Both sexes are considered, sex is a covariate in the analysis",
                           value = FALSE, shape = "square", fill = TRUE),
            conditionalPanel("input.sex", ns = ns,
              prettyCheckbox(ns("sex_int"), "Sex-by-group interaction is included in the analysis",
                             value = FALSE, shape = "square", fill = TRUE))),
          column(6, selectInput(ns("runs"), "Number of replication runs:", 1:3, selected = 1))
        ),
        fluidRow(
          column(6, numericInput(ns("std"), "Standard deviation within groups:", 2, min = 0)),
          column(6, selectInput(ns("m"), "Number of outcome variables:", 1:5))
        ),
        sd_source_ui(ns),
        uiOutput(ns("sd_info")),
        fluidRow(
          column(6, numericInput(ns("power"), "Power in percent", min = 1, max = 99, value = 80)),
          column(6, numericInput(ns("sl"), "Significance level:", value = 0.05, min = 0.001, max = 0.2, step = 0.005))
        ),
        fluidRow(column(3, actionButton(ns("calc"), "Calculate ")))
      ),
      mainPanel(width = 6,
        h4("Groups of the design"),
        uiOutput(ns("cells_info")),
        h4("Family of comparisons"),
        uiOutput(ns("family_info")),
        tableOutput(ns("family_table")),
        uiOutput(ns("result")),
        uiOutput(ns("transfer_ui")),
        uiOutput(ns("statement_ui"))
      )
    )
  )
}

## ---------------------------------------------------------------------------
## server; returns a reactiveVal with transfer requests for Classic GINGER

designServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    questions <- reactiveVal(list())
    transfer <- reactiveVal(NULL)
    result <- reactiveVal(NULL)

    defaults <- list(names = c("Treatment", "Genotype", "Factor 3", "Factor 4"),
                     levels = c("vehicle, drug", "WT, KO1, KO2", "a, b", "a, b"))

    output$factor_inputs <- renderUI({
      nf <- as.numeric(input$n_factors %||% 2)[1]
      tagList(lapply(seq_len(nf), function(i) fluidRow(
        column(5, textInput(ns(paste0("fname", i)), paste("Factor", i, "name:"),
                            isolate(input[[paste0("fname", i)]]) %||% defaults$names[i])),
        column(7, textInput(ns(paste0("flev", i)), "Levels (separated by commas):",
                            isolate(input[[paste0("flev", i)]]) %||% defaults$levels[i]))
      )))
    })

    parsed <- reactive({
      nf <- as.numeric(input$n_factors %||% 2)[1]
      nm <- vapply(seq_len(nf), function(i) input[[paste0("fname", i)]] %||% defaults$names[i], "")
      lv <- lapply(seq_len(nf), function(i) input[[paste0("flev", i)]] %||% defaults$levels[i])
      parse_factors(nm, lv)
    })
    factors <- reactive({ p <- parsed(); validate(need(is.null(p$error), p$error)); p$factors })
    all_cells <- reactive(cell_labels(design_cells(factors())))

    output$cell_select <- renderUI({
      cl <- all_cells()
      checkboxGroupInput(ns("cells"), "Groups included in the experiment:", cl, selected = cl)
    })
    present <- reactive({
      cl <- all_cells()
      if (input$design_type == "full" || is.null(input$cells)) rep(TRUE, length(cl)) else cl %in% input$cells
    })

    output$cells_info <- renderUI({
      pp <- parsed()
      if (!is.null(pp$error)) return(p(tags$b(pp$error)))
      cl <- all_cells(); pr <- present()
      HTML(paste0("<p>", sum(pr), " groups: ", paste(cl[pr], collapse = "; "), "</p>"))
    })

    ## options of the comparison to add
    output$q_options <- renderUI({
      fs <- factors(); fn <- names(fs)
      type <- input$q_type
      if (type == "cells") {
        cl <- all_cells()[present()]
        return(fluidRow(column(6, selectInput(ns("cell_i"), "Group:", cl, selected = cl[min(2, length(cl))])),
                        column(6, selectInput(ns("cell_j"), "compared with group:", cl, selected = cl[1]))))
      }
      f <- input$q_f %||% fn[1]; if (!f %in% fn) f <- fn[1]
      if (type == "levels") {
        others <- setdiff(fn, f)
        tagList(
          fluidRow(column(6, selectInput(ns("q_f"), "Factor:", fn, selected = f)),
                   column(6, radioButtons(ns("q_pairs"), "Comparisons:",
                                          c("All pairs of levels" = "all", "Each level vs reference" = "reference")))),
          conditionalPanel("input.q_pairs == 'reference'", ns = ns,
                           selectInput(ns("q_ref"), "Reference level:", fs[[f]])),
          if (length(others)) checkboxGroupInput(ns("q_within"),
            "Compare within each level of (other factors are averaged over):", others, inline = TRUE)
        )
      } else {
        if (length(fn) < 2) return(p("An interaction comparison needs at least two factors."))
        h <- input$q_h %||% fn[2]; if (!h %in% fn || h == f) h <- setdiff(fn, f)[1]
        others <- setdiff(fn, c(f, h))
        tagList(
          fluidRow(column(6, selectInput(ns("q_f"), "Effect of factor:", fn, selected = f)),
                   column(6, selectInput(ns("q_ref_f"), "Effect = each level vs reference level:", fs[[f]]))),
          fluidRow(column(6, selectInput(ns("q_h"), "compared between the levels of:", setdiff(fn, f), selected = h)),
                   column(6, radioButtons(ns("q_pairs"), "Comparisons:",
                                          c("All pairs of levels" = "all", "Each level vs reference" = "reference")))),
          conditionalPanel("input.q_pairs == 'reference'", ns = ns,
                           selectInput(ns("q_ref_h"), "Reference level:", fs[[h]])),
          if (length(others)) checkboxGroupInput(ns("q_within"),
            "Compare within each level of (other factors are averaged over):", others, inline = TRUE)
        )
      }
    })

    observeEvent(input$add_q, {
      fs <- factors(); fn <- names(fs)
      d <- input$q_delta
      if (is.null(d) || is.na(d) || d <= 0) {
        showNotification("Please specify a positive relevant difference.", type = "error"); return()
      }
      type <- input$q_type
      q <- list(type = type, delta = d)
      if (type == "cells") {
        q$cell_i <- input$cell_i; q$cell_j <- input$cell_j
        if (identical(q$cell_i, q$cell_j)) { showNotification("Please choose two different groups.", type = "error"); return() }
      } else {
        if (type == "interaction" && length(fn) < 2) return()
        q$f <- input$q_f %||% fn[1]; q$pairs <- input$q_pairs %||% "all"
        q$within <- intersect(input$q_within %||% character(0), fn)
        if (type == "levels") {
          q$ref <- input$q_ref %||% fs[[q$f]][1]
          if (!q$ref %in% fs[[q$f]]) q$ref <- fs[[q$f]][1]
          q$averaged <- setdiff(fn, c(q$f, q$within))
          q$levels <- fs[[q$f]]
        } else {
          q$h <- input$q_h %||% setdiff(fn, q$f)[1]
          q$ref_f <- input$q_ref_f %||% fs[[q$f]][1]; if (!q$ref_f %in% fs[[q$f]]) q$ref_f <- fs[[q$f]][1]
          q$ref_h <- input$q_ref_h %||% fs[[q$h]][1]; if (!q$ref_h %in% fs[[q$h]]) q$ref_h <- fs[[q$h]][1]
          q$f_levels <- fs[[q$f]]; q$h_levels <- fs[[q$h]]
          q$within <- setdiff(q$within, q$h)
          q$averaged <- setdiff(fn, c(q$f, q$h, q$within))
        }
      }
      res <- tryCatch(question_contrasts(q, fs, present()), error = function(e) NULL)
      if (is.null(res) || is.null(res$C)) {
        showNotification("These comparisons cannot be formed with the groups of the design.", type = "error"); return()
      }
      if (length(res$skipped))
        showNotification(paste0(length(res$skipped), " comparison(s) skipped because groups are missing: ",
                                paste(res$skipped, collapse = "; ")), type = "warning", duration = 10)
      questions(c(questions(), list(q)))
      result(NULL)
    })
    observeEvent(input$clear_q, { questions(list()); result(NULL) })
    ## a displayed result no longer applies when the design or the parameters change
    observeEvent(list(parsed(), input$design_type, input$cells, input$correction, input$sex, input$sex_int,
                      input$runs, input$std, input$sd_source, input$n_pilot,
                      input$m, input$power, input$sl), result(NULL), ignoreInit = TRUE)

    ## standard deviation used for planning (upper confidence bound if from a pilot experiment)
    sdp <- reactive(sd_planning(input$std, input$sd_source %||% "large", input$n_pilot))
    output$sd_info <- renderUI({ req(input$std); sd_info_html(sdp()) })

    ## current family (rebuilt from the stored questions for the current design)
    family <- reactive({
      qs <- questions()
      if (!length(qs)) return(NULL)
      fs <- factors(); pr <- present()
      built <- lapply(qs, function(q) tryCatch(question_contrasts(q, fs, pr), error = function(e) NULL))
      if (any(vapply(built, is.null, TRUE)))
        return(list(error = "The design has changed so that some comparisons no longer fit. Please clear the family and add the comparisons again."))
      fam <- build_family(built, pr)
      if (is.null(fam$C)) return(list(error = "No comparison can be formed with the groups of the design."))
      fam
    })

    output$family_info <- renderUI({
      fam <- family()
      if (is.null(fam)) return(p("No comparisons yet. Choose a type of comparison and click 'Add to family'."))
      if (!is.null(fam$error)) return(p(tags$b(fam$error)))
      qs <- questions()
      HTML(paste0("<p>", nrow(fam$C), " comparison(s) from ", length(qs), " question(s):</p><ol>",
                  paste0("<li>", vapply(qs, question_description, ""), " (difference ",
                         vapply(qs, function(q) format(q$delta), ""), ")</li>", collapse = ""), "</ol>"))
    })

    output$family_table <- renderTable({
      fam <- family(); if (is.null(fam) || !is.null(fam$error)) return(NULL)
      res <- result()
      tab <- data.frame(`#` = seq_len(nrow(fam$C)), Comparison = fam$labels, Question = fam$question,
                        Difference = fam$delta, `Sum of squared coefficients` = round(rowSums(fam$C^2), 3),
                        check.names = FALSE)
      if (!is.null(res) && identical(res$labels, fam$labels)) {
        pcol <- if (is.null(res$power_at_s)) "Power (%)" else "Expected power (%)"
        tab[[pcol]] <- sprintf("%.2f", 100 * res$power)
        tab[[pcol]][res$determining] <- paste0(tab[[pcol]][res$determining], " *")
        if (!is.null(res$power_at_s)) tab$`Power if SD = s (%)` <- sprintf("%.2f", 100 * res$power_at_s)
      }
      tab
    }, striped = TRUE, spacing = "xs")

    observeEvent(input$calc, {
      fam <- family()
      if (is.null(fam)) { showNotification("Please add at least one comparison to the family.", type = "error"); return() }
      if (!is.null(fam$error)) { showNotification(fam$error, type = "error"); return() }
      sl <- input$sl; std <- input$std; pw <- input$power
      if (is.null(sl) || is.na(sl) || sl <= 0 || sl >= 0.5) { showNotification("Please specify a significance level between 0 and 0.5.", type = "error"); return() }
      sdp_ <- sdp()
      if (is.character(sdp_)) { showNotification(sdp_, type = "error"); return() }
      if (is.null(pw) || is.na(pw) || pw <= 0 || pw >= 100) { showNotification("Please specify a power between 1 and 99 percent.", type = "error"); return() }
      sex <- isTRUE(input$sex); inter <- sex && isTRUE(input$sex_int); runs <- as.numeric(input$runs)
      r <- withProgress(message = "Computing sample size ...", value = 0.5,
        design_n(fam, sigma = sdp_$s, nu_p = if (sdp_$source == "pilot") sdp_$df else NA, power = pw / 100, alpha = sl, m = as.numeric(input$m),
                 method = input$correction, sex = sex, interaction = inter, runs = runs,
                 factors = factors(), present = present()))
      if (is.null(r)) {
        showModal(modalDialog(title = "No sample size found",
          "More than 1000 subjects per group would be required. Please verify the relevant differences and the standard deviation.",
          easyClose = TRUE, footer = modalButton("cancel")))
        result(NULL); return()
      }
      r$labels <- fam$labels; r$sex <- sex; r$interaction <- inter; r$runs <- runs
      r$mapping <- main_app_mapping(fam, factors(), present(), input$correction)
      r$settings <- list(sl = sl, std = sdp_$s, sdp = sdp_, power = pw, m = as.numeric(input$m), method = input$correction,
                         delta = unique(fam$delta))
      result(r)
    })

    output$result <- renderUI({
      r <- result(); if (is.null(r)) return(NULL)
      fam <- family()
      details <- c(
        paste0("Number of groups: ", r$cells, "; total: ", r$total, " subjects."),
        paste0(if (is.null(r$power_at_s)) "Lowest power" else "Lowest expected power", " among the comparisons: ", sprintf("%.2f", 100 * min(r$power)),
               " % (comparison ", r$determining, ", marked with * in the table: ", fam$labels[r$determining], ")."),
        paste0("Critical value: ", sprintf("%.4f", r$crit), " (",
               if (r$settings$method == "bonferroni") "Bonferroni" else
               if (r$settings$method == "none") "no correction for multiple testing" else if (!is.null(r$exact))
                 paste0("exact, ", r$exact$method, " structure") else "maximum-t", "); error degrees of freedom: ", r$df, "."),
        if (r$settings$sdp$source == "pilot") paste0("Expected power: power averaged over the uncertainty of the SD of ",
          format(r$settings$sdp$s), " from a pilot experiment with ", r$settings$sdp$n_pilot, " animals (",
          r$settings$sdp$df, " degrees of freedom). Lowest power if the true SD equals ", format(r$settings$sdp$s), ": ",
          sprintf("%.2f", 100 * min(r$power_at_s)), "%. Probability that the actual power is below ", r$settings$power,
          "% (for at least one comparison): ", sprintf("%.1f", 100 * r$prob_below), "%."),
        if (r$sex || r$runs > 1) paste0("Balanced allocation within each group: ",
          paste(c(if (r$sex) paste0(r$n / 2, " per sex"), if (r$runs > 1) paste0(r$n / r$runs, " per replication run")), collapse = ", "),
          if (r$n_unbalanced < r$n) paste0(" (without the balancing constraint, ", r$n_unbalanced, " per group would suffice)") else "", ".")
      )
      HTML(paste0("<div class='well'> <br> <p>The required sample size per group is: </p> <div id='valuetextstyle'>", r$n,
                  "</div> <br>", paste0("<p>", details, "</p>", collapse = ""), "</div>"))
    })

    output$transfer_ui <- renderUI({
      r <- result(); if (is.null(r)) return(NULL)
      mp <- r$mapping
      if (is.null(mp)) return(p(tags$em("This family of comparisons cannot be specified in Classic GINGER; the result above is computed here.")))
      desc <- paste0(mp$method, if (mp$method == "Bonferroni") paste0(" (", mp$j, " comparisons)") else "",
                     if (mp$effects) paste0(", comparing treatment effects (", mp$factor, ") between ", mp$G, " strata") else
                       paste0(", ", mp$k, " groups"))
      tagList(p(paste0("This family corresponds to the following setting of Classic GINGER: ", desc, ".")),
              actionButton(ns("transfer"), "Use these settings in Classic GINGER"), br(), br())
    })
    observeEvent(input$transfer, {
      r <- result(); req(r, r$mapping)
      transfer(c(r$mapping, list(delta = r$settings$delta, std = r$settings$sdp$s, sdp = r$settings$sdp,
                                 power = r$settings$power,
                                 sl = r$settings$sl, m = r$settings$m, sex = r$sex, sex_int = r$interaction,
                                 runs = r$runs, stamp = Sys.time())))
    })

    output$statement_ui <- renderUI({
      r <- result(); if (is.null(r)) return(NULL)
      tagList(
        p("Here you can generate a standard text to describe the sample size calculation. Please provide the name of the outcome variable and its units of measurement:"),
        fluidRow(column(6, textInput(ns("ep_name"), "Name of outcome variable:")),
                 column(6, textInput(ns("ep_unit"), "Units of measurement:"))),
        fluidRow(column(6, selectInput(ns("style"), "Statement style:", statement_styles, selected = 1)),
                 column(6, br(), actionButton(ns("gen"), "Generate"))), br(),
        uiOutput(ns("statement")), uiOutput(ns("clip")),
        br(), h4("Analysis notebook"),
        p("Download a Quarto notebook (.qmd) with R code that reads your data (one row per measured outcome value), fits the planned ANOVA model, tests the pre-specified comparisons with the planned multiplicity correction, and shows the data as boxplots with brackets and asterisks for significant comparisons. The data template (CSV) has the format expected by the notebook. Name and units of the outcome variable are taken from the fields above."),
        radioButtons(ns("csv_type"), "CSV format of the data template:",
                     c("Semicolon-separated, decimal comma (csv2)" = "csv2",
                       "Comma-separated, decimal point (csv)" = "csv"), selected = "csv2", inline = TRUE),
        downloadButton(ns("dl_qmd"), "Download Quarto notebook"),
        downloadButton(ns("dl_csv"), "Download data template (CSV)"),
        br(), br(), h4("Reproducible sample size calculation"),
        p("Download a Quarto notebook (.qmd) that reproduces this sample size calculation in R, with the same functions as the app, and generates all four statement styles. The assumptions (standard deviation, relevant differences, power, significance level, number of outcome variables, multiplicity correction, sex and replication runs) can be changed in RStudio; the design and the comparisons stay fixed. Requires the R packages mvtnorm and knitr."),
        downloadButton(ns("dl_ss"), "Download sample size notebook"),
        br(), br()
      )
    })
    statement <- reactive({
      req(input$gen > 0)
      r <- result(); req(r, isolate(input$ep_name) != "", isolate(input$ep_unit) != "")
      input$gen
      design_statement(r, family(), questions(), factors(), present(), r$settings,
                       isolate(input$ep_name), isolate(input$ep_unit), input$style %||% 1)
    })
    output$statement <- renderUI(HTML(paste0("<p>", gsub("\n", "<br>", htmltools::htmlEscape(statement())), "</p>")))

    ## analysis notebook and data template
    ep_name <- reactive(if (nzchar(trimws(input$ep_name %||% ""))) trimws(input$ep_name) else "outcome")
    ep_unit <- reactive(trimws(input$ep_unit %||% ""))
    output$dl_qmd <- downloadHandler(
      filename = function() paste0("GINGER2_analysis_", outcome_column(ep_name()), ".qmd"),
      content = function(file) {
        r <- result(); req(r)
        stmt <- if (nzchar(trimws(input$ep_name %||% "")) && nzchar(ep_unit()))
          design_statement(r, family(), questions(), factors(), present(), r$settings,
                           ep_name(), ep_unit(), input$style %||% 1) else NULL
        txt <- make_qmd(r, family(), questions(), factors(), present(), r$settings, ep_name(), ep_unit(), stmt)
        writeLines(enc2utf8(txt), file, useBytes = TRUE)
      })
    output$dl_ss <- downloadHandler(
      filename = function() paste0("GINGER2_samplesize_", outcome_column(ep_name()), ".qmd"),
      content = function(file) {
        r <- result(); req(r)
        txt <- make_samplesize_qmd(r, family(), questions(), factors(), present(), r$settings, ep_name(), ep_unit())
        writeLines(enc2utf8(txt), file, useBytes = TRUE)
      })
    output$dl_csv <- downloadHandler(
      filename = function() paste0(outcome_column(ep_name()), "_data.csv"),
      content = function(file) {
        r <- result(); req(r)
        tmpl <- make_data_template(factors(), present(), r$n, r$sex, r$runs, outcome_column(ep_name()))
        if (identical(input$csv_type %||% "csv2", "csv2")) write.csv2(tmpl, file, row.names = FALSE, na = "") else
          write.csv(tmpl, file, row.names = FALSE, na = "")
      })
    output$clip <- renderUI(rclipButton(ns("copy"), "Copy to Clipboard", statement(), modal = FALSE, icon = icon("clipboard")))

    list(transfer = transfer, questions = questions, result = result, family = family)
  })
}
