## GINGER2 - Precision tab (module)
## Sample size for descriptive or exploratory experiments whose aim is to estimate
## the group means or the standard deviation with a desired precision. Groups are
## combinations of factor levels, as in the design assistant.

precisionUI <- function(id) {
  ns <- NS(id)
  tabPanel("Precision", value = "precision",
    br(),
    sidebarLayout(
      sidebarPanel(class = "well", width = 6,
        fluidRow(column(12, h4("Precision"),
          p("Sample size for descriptive or exploratory experiments, whose aim is to estimate the mean or the standard deviation of an outcome variable in each group with a desired precision. Describe the groups as combinations of factor levels (e.g. sex and genotype)."))),
        h5(tags$b("1. Factors")),
        fluidRow(column(6, selectInput(ns("n_factors"), "Number of factors:", 1:4, selected = 2))),
        uiOutput(ns("factor_inputs")),
        h5(tags$b("2. Design")),
        radioButtons(ns("design_type"), NULL,
                     c("Full factorial (all combinations of factor levels)" = "full",
                       "Selected combinations only" = "selected")),
        conditionalPanel("input.design_type == 'selected'", ns = ns, uiOutput(ns("cell_select"))),
        h5(tags$b("3. What should be estimated?")),
        radioButtons(ns("target"), NULL,
                     c("The mean in each group (confidence interval)" = "mean",
                       "The standard deviation" = "sd")),
        conditionalPanel("input.target == 'mean'", ns = ns,
          fluidRow(
            column(6, numericInput(ns("conf"), "Confidence level of the interval (%):", 95, min = 50, max = 99.9, step = 1)),
            column(6, radioButtons(ns("pooled_m"), "The interval uses:",
                                   c("the pooled SD of all groups (linear model)" = "pooled",
                                     "the SD of the respective group" = "own")))
          ),
          radioButtons(ns("hw_type"), "Target half-width of the interval, given as:",
                       c("Absolute value (units of the outcome)" = "absolute",
                         "Multiple of the within-group SD" = "sd",
                         "Percentage of an assumed mean" = "relative"), inline = FALSE),
          fluidRow(
            column(6, numericInput(ns("hw_value"), "Target half-width (outcome units):", 5, min = 0)),
            column(6, conditionalPanel("input.hw_type == 'relative'", ns = ns,
                                       numericInput(ns("mu0"), "Assumed mean:", 50, min = 0)))
          ),
          conditionalPanel("input.hw_type != 'sd'", ns = ns,
            numericInput(ns("std"), "Standard deviation within groups:", 10, min = 0),
            sd_source_ui(ns, help = "The uncertainty of the SD estimate is taken into account: with a known SD, the observed SD of the planned experiment varies according to a chi-squared distribution; with an SD from a pilot experiment, the ratio of the two SD estimates follows an F distribution (with number of animals in the pilot - 1 degrees of freedom)."),
            uiOutput(ns("sd_info"))
          ),
          radioButtons(ns("criterion"), "Criterion:",
                       c("Assurance: the half-width is at most the target with a given probability" = "assurance",
                         "Expected half-width: on average, the half-width is at most the target" = "expected")),
          conditionalPanel("input.criterion == 'assurance'", ns = ns,
            numericInput(ns("gamma_m"), "Probability (assurance, %):", 90, min = 1, max = 99.9))
        ),
        conditionalPanel("input.target == 'sd'", ns = ns,
          radioButtons(ns("pooled_s"), "Standard deviation of interest:",
                       c("Common (pooled) standard deviation of all groups" = "pooled",
                         "Standard deviation in each group" = "own")),
          radioButtons(ns("formulation"), "Precision requirement:",
                       c("The estimate is within \u00b1r of the true SD with a given probability" = "probability",
                         "The confidence interval for the SD deviates by at most r from the estimate" = "ci")),
          fluidRow(
            column(6, numericInput(ns("r"), "Relative precision r (%):", 20, min = 1, max = 99)),
            column(6,
              conditionalPanel("input.formulation == 'probability'", ns = ns,
                numericInput(ns("gamma_s"), "Probability (%):", 90, min = 1, max = 99.9)),
              conditionalPanel("input.formulation == 'ci'", ns = ns,
                numericInput(ns("conf_s"), "Confidence level of the interval (%):", 95, min = 50, max = 99.9, step = 1)))
          ),
          helpText("No assumption about the size of the SD is needed. The precision of an SD estimate relies more strongly on normally distributed data than the precision of a mean.")
        ),
        fluidRow(column(3, actionButton(ns("calc"), "Calculate ")))
      ),
      mainPanel(width = 6,
        h4("Groups of the design"),
        uiOutput(ns("cells_info")),
        uiOutput(ns("result")),
        plotOutput(ns("curve"), height = "300px"),
        uiOutput(ns("statement_ui"))
      )
    )
  )
}

precisionServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    result <- reactiveVal(NULL)
    defaults <- list(names = c("Sex", "Genotype", "Factor 3", "Factor 4"),
                     levels = c("female, male", "WT, KO", "a, b", "a, b"))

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
    output$sd_info <- renderUI({
      req(input$std)
      sdp <- sd_planning(input$std, input$sd_source %||% "large", input$n_pilot)
      if (is.character(sdp)) HTML(paste0("<p style='color:#a94442'>", sdp, "</p>")) else NULL
    })

    ## label and value of the target half-width follow its type; the last value of each type is kept
    hw_labels <- c(absolute = "Target half-width (outcome units):", sd = "Target half-width (SDs):",
                   relative = "Target half-width (% of assumed mean):")
    hw_memory <- reactiveValues(absolute = 5, sd = 1, relative = 20, current = "absolute")
    observeEvent(input$hw_type, {
      new <- input$hw_type; old <- hw_memory$current
      if (identical(new, old)) return()
      v <- input$hw_value
      if (!is.null(v) && !is.na(v)) hw_memory[[old]] <- v
      hw_memory$current <- new
      updateNumericInput(session, "hw_value", label = hw_labels[[new]], value = hw_memory[[new]])
    }, ignoreInit = TRUE)

    ## any change of the inputs invalidates the result
    observeEvent(list(parsed(), present(), input$target, input$conf, input$pooled_m, input$hw_type, input$hw_value,
                      input$mu0, input$std, input$sd_source, input$n_pilot, input$criterion, input$gamma_m,
                      input$pooled_s, input$formulation, input$r, input$gamma_s, input$conf_s),
                 result(NULL), ignoreInit = TRUE)

    settings <- reactive({
      G <- sum(present())
      if (input$target == "mean") {
        hw_type <- input$hw_type
        sdp <- if (hw_type == "sd") list(s = 1, source = "large") else
          sd_planning(input$std, input$sd_source %||% "large", input$n_pilot)
        if (is.character(sdp)) return(sdp)
        w <- switch(hw_type, absolute = input$hw_value, sd = input$hw_value,
                    relative = input$hw_value / 100 * input$mu0)
        if (hw_type == "relative" && (is.null(input$mu0) || is.na(input$mu0) || input$mu0 <= 0))
          return("Please specify a positive assumed mean.")
        list(target = "mean", G = G, pooled = input$pooled_m == "pooled", conf = input$conf / 100,
             gamma = (input$gamma_m %||% 90) / 100, criterion = input$criterion,
             w = w, sigma = sdp$s, nu_p = if (identical(sdp$source, "pilot")) sdp$df else NA,
             hw_type = hw_type, hw_value = input$hw_value, mu0 = input$mu0, sdp = sdp)
      } else {
        list(target = "sd", G = G, pooled = input$pooled_s == "pooled",
             conf = (if (input$formulation == "ci") input$conf_s else 95) / 100,
             gamma = (input$gamma_s %||% 90) / 100, formulation = input$formulation, r = input$r / 100)
      }
    })

    observeEvent(input$calc, {
      st <- settings()
      if (is.character(st)) { showNotification(st, type = "error"); return() }
      if (st$G < 1) { showNotification("Please select at least one group.", type = "error"); return() }
      msg <- prec_check(st)
      if (!is.null(msg)) { showNotification(msg, type = "error"); return() }
      r <- prec_n(st)
      if (is.null(r)) { showNotification("More than 2000 animals per group would be required.", type = "error"); return() }
      r$settings <- st
      result(r)
    })

    output$result <- renderUI({
      r <- result(); if (is.null(r)) return(NULL)
      st <- r$settings
      fmt <- function(x, d = 2) format(round(x, d), nsmall = d)
      details <- if (st$target == "mean") {
        unit_hw <- if (st$hw_type == "sd") " SD" else ""
        c(paste0("Number of groups: ", st$G, "; total: ", r$total, " animals. Degrees of freedom of the SD: ", r$df,
                 if (st$pooled) " (pooled over all groups)" else " (each group)", "."),
          paste0("Target half-width of the ", round(100 * st$conf, 1), "% confidence interval: ", format(signif(st$w, 4)), unit_hw, "."),
          paste0("Probability that the half-width is at most the target (assurance): ", fmt(100 * r$prob, 1), " %",
                 if (st$criterion == "assurance") paste0(" (required: ", round(100 * st$gamma, 1), " %)") else "", "."),
          paste0("Expected half-width: ", format(signif(r$expected_hw, 4)), unit_hw,
                 if (st$criterion == "expected") paste0(" (required: at most ", format(signif(st$w, 4)), unit_hw, ")") else "",
                 "; half-width if the observed SD equals ", if (st$hw_type == "sd") "the true SD" else format(st$sigma), ": ",
                 format(signif(r$hw_at_sigma, 4)), unit_hw, "."),
          if (!is.na(st$nu_p)) paste0("The SD of ", format(st$sigma), " was estimated in a pilot experiment with ", st$sdp$n_pilot,
                                      " animals (", st$nu_p, " degrees of freedom); its uncertainty is taken into account."),
          if (!is.null(r$prev)) paste0("With ", r$n - 1, " animals per group: ",
            if (st$criterion == "assurance") paste0("assurance ", fmt(100 * r$prev$prob, 1), " %") else
              paste0("expected half-width ", format(signif(r$prev$expected_hw, 4)), unit_hw), "."))
      } else {
        c(paste0("Number of groups: ", st$G, "; total: ", r$total, " animals. Degrees of freedom of the SD estimate: ", r$df,
                 if (st$pooled) " (pooled over all groups)" else " (each group)", "."),
          paste0("Probability that the estimated SD is within \u00b1", round(100 * st$r, 1), "% of the true SD: ", fmt(100 * r$prob, 1), " %",
                 if (st$formulation == "probability") paste0(" (required: ", round(100 * st$gamma, 1), " %)") else "", "."),
          paste0(round(100 * st$conf, 1), "% confidence interval for the SD: from ", fmt(r$ci_lo, 3), " to ", fmt(r$ci_hi, 3),
                 " times the estimate (largest deviation ", fmt(100 * r$ci_dev, 1), " %",
                 if (st$formulation == "ci") paste0("; required: at most ", round(100 * st$r, 1), " %") else "", ")."),
          if (!is.null(r$prev)) paste0("With ", r$n - 1, " animals per group: ",
            if (st$formulation == "probability") paste0("probability ", fmt(100 * r$prev$prob, 1), " %") else
              paste0("largest deviation of the confidence limits ", fmt(100 * r$prev$ci_dev, 1), " %"), "."))
      }
      HTML(paste0("<div class='well'> <br> <p>The required sample size per group is: </p> <div id='valuetextstyle'>", r$n,
                  "</div> <br>", paste0("<p>", details, "</p>", collapse = ""), "</div>"))
    })

    output$curve <- renderPlot({
      r <- result(); req(r)
      st <- r$settings
      nn <- unique(pmax(2, round(seq(max(2, r$n / 3), r$n * 2, length.out = 40))))
      ev <- lapply(nn, prec_eval, st = st); keep <- !vapply(ev, is.null, TRUE); nn <- nn[keep]; ev <- ev[keep]
      par(mar = c(4, 4.5, 1, 1))
      if ((st$target == "mean" && st$criterion == "assurance") || (st$target == "sd" && st$formulation == "probability")) {
        y <- 100 * vapply(ev, `[[`, 0, "prob")
        plot(nn, y, type = "l", lwd = 2, ylim = c(0, 100), xlab = "Animals per group",
             ylab = if (st$target == "mean") "P(half-width \u2264 target) (%)" else "P(SD within \u00b1r) (%)")
        abline(h = 100 * st$gamma, lty = 2)
      } else if (st$target == "mean") {
        y <- vapply(ev, `[[`, 0, "expected_hw")
        plot(nn, y, type = "l", lwd = 2, xlab = "Animals per group", ylab = "Expected half-width")
        abline(h = st$w, lty = 2)
      } else {
        y <- 100 * vapply(ev, `[[`, 0, "ci_dev")
        plot(nn, y, type = "l", lwd = 2, xlab = "Animals per group", ylab = "Largest deviation of CI limits (%)")
        abline(h = 100 * st$r, lty = 2)
      }
      abline(v = r$n, lty = 3)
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
        p("Download a Quarto notebook (.qmd) with R code that reads your data (one row per measured outcome value), estimates the mean and the standard deviation in each group and the pooled standard deviation with confidence intervals, compares the achieved precision with the planned one, and plots the data. The data template (CSV) has the format expected by the notebook."),
        radioButtons(ns("csv_type"), "CSV format of the data template:",
                     c("Semicolon-separated, decimal comma (csv2)" = "csv2",
                       "Comma-separated, decimal point (csv)" = "csv"), selected = "csv2", inline = TRUE),
        downloadButton(ns("dl_qmd"), "Download Quarto notebook"),
        downloadButton(ns("dl_csv"), "Download data template (CSV)"),
        br(), br(), h4("Reproducible sample size calculation"),
        p("Download a Quarto notebook (.qmd) that reproduces this sample size calculation in R, with the same functions as the app, and generates all four statement styles. The assumptions can be changed in RStudio. Requires the R package knitr."),
        downloadButton(ns("dl_ss"), "Download sample size notebook"),
        br(), br()
      )
    })
    statement <- reactive({
      req(input$gen > 0)
      r <- result(); req(r, isolate(input$ep_name) != "")
      input$gen
      precision_statement(r, r$settings, factors(), present(), isolate(input$ep_name), isolate(input$ep_unit), input$style %||% 1)
    })
    output$statement <- renderUI(HTML(paste0("<p>", gsub("\n", "<br>", htmltools::htmlEscape(statement())), "</p>")))
    output$clip <- renderUI(rclipButton(ns("copy"), "Copy to Clipboard", statement(), modal = FALSE, icon = icon("clipboard")))

    ep_name <- reactive(if (nzchar(trimws(input$ep_name %||% ""))) trimws(input$ep_name) else "outcome")
    ep_unit <- reactive(trimws(input$ep_unit %||% ""))
    output$dl_qmd <- downloadHandler(
      filename = function() paste0("GINGER2_precision_analysis_", outcome_column(ep_name()), ".qmd"),
      content = function(file) {
        r <- result(); req(r)
        stmt <- if (nzchar(trimws(input$ep_name %||% "")))
          precision_statement(r, r$settings, factors(), present(), ep_name(), ep_unit(), input$style %||% 1) else NULL
        txt <- make_precision_qmd(r, r$settings, factors(), present(), ep_name(), ep_unit(), stmt)
        writeLines(enc2utf8(txt), file, useBytes = TRUE)
      })
    output$dl_ss <- downloadHandler(
      filename = function() paste0("GINGER2_precision_samplesize_", outcome_column(ep_name()), ".qmd"),
      content = function(file) {
        r <- result(); req(r)
        txt <- make_precision_ss_qmd(r, r$settings, factors(), present(), ep_name(), ep_unit())
        writeLines(enc2utf8(txt), file, useBytes = TRUE)
      })
    output$dl_csv <- downloadHandler(
      filename = function() paste0(outcome_column(ep_name()), "_data.csv"),
      content = function(file) {
        r <- result(); req(r)
        tmpl <- make_data_template(factors(), present(), r$n, FALSE, 1, outcome_column(ep_name()))
        if (identical(input$csv_type %||% "csv2", "csv2")) write.csv2(tmpl, file, row.names = FALSE, na = "") else
          write.csv(tmpl, file, row.names = FALSE, na = "")
      })

    list(result = result)
  })
}
