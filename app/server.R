function(input, output, session){

  ## local use via the launcher: stop R when the browser tab is closed
  if (isTRUE(getOption("GINGER2.local", FALSE))) session$onSessionEnded(function() stopApp())

  ## 'Power' contains the design assistant and Classic GINGER
  go_power <- function(sub) {
    updateNavbarPage(session, "navbar", "power")
    updateTabsetPanel(session, "power_tabs", sub)
  }
  ## design assistant; settings can be transferred to Classic GINGER
  pending_j <- reactiveVal(NULL)
  da <- designServer("design")
  pr <- precisionServer("precision")
  observeEvent(da$transfer(), {
    t <- da$transfer()
    pending_j(if (t$method == "Bonferroni") t$j else NULL)
    updatePrettyRadioButtons(session, "method", selected = t$method)
    updatePrettyCheckbox(session, "effects", value = isTRUE(t$effects))
    if (isTRUE(t$effects)) updateSelectInput(session, "number_strata", selected = t$G) else
      updateSelectInput(session, "number_groups", selected = t$k)
    if (t$method == "Bonferroni") updateNumericInput(session, "num.group.comp", value = t$j)
    updateSelectInput(session, "number_outcomes", selected = t$m)
    updatePrettyCheckbox(session, "sex", value = isTRUE(t$sex))
    updatePrettyCheckbox(session, "sex_int", value = isTRUE(t$sex_int))
    updateSelectInput(session, "number_runs", selected = t$runs)
    updateNumericInput(session, "diff", value = t$delta)
    updateNumericInput(session, "std", value = t$std)
    updatePrettyRadioButtons(session, "sd_source", selected = t$sdp$source %||% "large")
    if (identical(t$sdp$source, "pilot")) {
      updateNumericInput(session, "n_pilot", value = t$sdp$n_pilot)
    }
    updateNumericInput(session, "power", value = t$power)
    updateNumericInput(session, "sl", value = t$sl)
    go_power("compute")
    showNotification("The settings of the design assistant were transferred to Classic GINGER. Click 'Calculate' to compute the sample size.", duration = 8)
  })
  observeEvent(input$num.group.comp, {
    if (!is.null(pending_j()) && identical(as.numeric(input$num.group.comp), as.numeric(pending_j()))) pending_j(NULL)
  })

    
  observeEvent(input$refresh, {shinyjs::reset("method")
      shinyjs::reset("k")
      shinyjs::reset("no")
      shinyjs::reset("diff")
      shinyjs::reset("sd")
      updatePrettyRadioButtons(session, "sd_source", selected = "large")
      updateNumericInput(session, "n_pilot", value = 10)
      shinyjs::reset("power")
      shinyjs::reset("sl")
      shinyjs::reset("sexdiv")
      shinyjs::reset("effectsdiv")
      shinyjs::reset("runs")
      updateTabsetPanel(session, "resultstabset", "Parameters")
      
      }
      )
  
  observeEvent(input$link_power, go_power("design"))
  
  observeEvent(input$link_design, go_power("design"))

  observeEvent(input$link_technical, {
      updateNavbarPage(session, "navbar", "technical")
    })
  
  observeEvent(input$link_precision, {
      updateNavbarPage(session, "navbar", "precision")
  })
  observeEvent(input$link_help, {
      updateNavbarPage(session, "navbar", "help")
    })
  
#if correction method = bonferroni ask for comparisons
  output$group_comparisons <- renderUI({
    req(input$method, input$number_groups)
    effects <- isTRUE(input$effects)
    # number of compared units: groups, or strata (treatment effects)
    u <- if(effects) as.numeric(input$number_strata) else as.numeric(input$number_groups)
    sym <- if(effects) "G" else "k"
    if(input$method == "Bonferroni"){
      max_groups <- u*(u-1)/2
      value <- isolate(pending_j()) %||% (u*(u-1)/2)
      value <- min(value, max_groups)
      numericInput("num.group.comp",
                   if(effects) "Number of comparisons of treatment effects" else "Number of group comparisons",
                   min=1, max=max_groups, value = value)
    } else if(input$method == "None"){
      return((''))
    } else {
      num_groups <- switch(input$method, 
                           Tukey = paste0('\\frac{', sym, ' \\cdot (', sym, '-1)}{2}  = ',(u-1)/2*u), 
                           Dunnett = paste0(sym, '-1 = ', u-1))
      withMathJax(HTML(paste0('<p> Number of comparisons', if(effects) ' of treatment effects' else '',
                              ': </p>\\(', num_groups, '\\)')))
    }
  })
  
  out <- eventReactive(input$start,{
    req(input$diff,input$std, input$method, input$number_groups, input$power, input$sl)
    alpha <- as.numeric(input$sl)
    if (is.na(alpha) || alpha <= 0 || alpha >= 0.5) {
      showModal(modalDialog(title = "Invalid significance level",
                "Please specify a significance level between 0 and 0.5.",
                easyClose = TRUE, footer = modalButton("cancel")))
      return(list(samplesize = "", actPower = ""))
    }
    # comparisons of treatment effects between G strata (k = 2G groups):
    # each comparison is a difference of differences with sum of squared
    # contrast coefficients v = 4; Tukey/Dunnett refer to the G effects
    effects <- isTRUE(input$effects)
    G <- if(effects) as.numeric(input$number_strata) else NA
    k <- if(effects) 2*G else as.numeric(input$number_groups)
    u <- if(effects) G else k   # number of compared units
    #check for value of number of group comparisons
    num.group.comp <- switch(input$method, 
                             Dunnett = u-1, 
                             Tukey = (u-1)/2*u, 
                             Bonferroni = input$num.group.comp, 
                             None =  1)
    if(input$method == "Bonferroni" && (is.null(num.group.comp) || is.na(num.group.comp) ||
                                        num.group.comp < 1 || num.group.comp > u*(u-1)/2)){
      showModal(modalDialog(title = "Invalid number of group comparisons",
                            HTML(paste0("Please specify between 1 and ", u*(u-1)/2,
                                        if(effects) " comparisons of treatment effects." else " group comparisons.")),
                            easyClose = TRUE, footer = modalButton("cancel")))
      return(list(samplesize = "", actPower = ""))
    }
    sdp <- sd_planning(input$std, input$sd_source %||% "large", input$n_pilot)
    if (is.character(sdp)) {
      showModal(modalDialog(title = "Invalid standard deviation", sdp, easyClose = TRUE, footer = modalButton("cancel")))
      return(list(samplesize = "", actPower = ""))
    }
    eff_size <- abs(input$diff/sdp$s)
    sex <- isTRUE(input$sex)
    interaction <- sex && isTRUE(input$sex_int)
    runs <- as.numeric(input$number_runs)

    res <- ginger_n(k = k, psi = eff_size, power = as.numeric(input$power)/100,
                    method = input$method, alpha = alpha,
                    m = as.numeric(input$number_outcomes), j = num.group.comp,
                    sex = sex, interaction = interaction, runs = runs,
                    nmeans = u, v = if(effects) 4 else 2,
                    nu_p = if (sdp$source == "pilot") sdp$df else NA)
    if(is.null(res)){
      showModal(modalDialog(
        title = "No sample size found", 
        HTML("Effect size too low: more than 1000 subjects per group would be required. <br/> Please verify difference between means and/or within-group standard deviation"),
        easyClose = TRUE,
        footer = tagList(modalButton("cancel"))
      ))
      return(list(samplesize = "", actPower = ""))
    }
    list(samplesize = res$n, actPower = paste0(format(round(res$actual_power*100, 2), nsmall = 2), " %"),
         n_unbalanced = res$n_unbalanced, df = res$df, sex = sex, interaction = interaction, runs = runs,
         effects = effects, G = G, k = k, j = num.group.comp, method = input$method, sdp = sdp,
         power_at_s = res$power_at_s, prob_below = res$prob_below)
  })

  observeEvent(input$start, {
    updateTabsetPanel(session, "resultstabset", "Results and Statement generation")
  })
  
  observeEvent(input$email, {
    removeModal()
  })
  
  output$valueText <- renderUI({
    out <- out()
    details <- ""
    if(out$samplesize != "" && out$effects){
      details <- paste0("<p> Number of groups: ", out$k, " (", out$G, " strata, each with a treated and a control group); total: ",
                        out$k * out$samplesize, " subjects.</p>")
    }
    if(out$samplesize != "" && identical(out$sdp$source, "pilot")){
      details <- paste0(details, "<p> Power if the true SD equals ", format(out$sdp$s), ": ",
                        format(round(out$power_at_s * 100, 2), nsmall = 2), " %</p>",
                        "<p> Probability that the actual power is below ", isolate(input$power), "%: ",
                        format(round(out$prob_below * 100, 1), nsmall = 1), " %</p>",
                        "<p> (Expected power: averaged over the uncertainty of the SD from a pilot experiment with ",
                        out$sdp$n_pilot, " animals, ", out$sdp$df, " degrees of freedom.)</p>")
    }
    if(out$samplesize != "" && (out$sex || out$runs > 1)){
      alloc <- c(if(out$sex) paste0(out$samplesize/2, " per sex"),
                 if(out$runs > 1) paste0(out$samplesize/out$runs, " per replication run"))
      details <- paste0(details, "<p> Balanced allocation within each group: ", paste(alloc, collapse = ", "), ".",
                        if(out$n_unbalanced < out$samplesize)
                          paste0(" (Without the balancing constraint, ", out$n_unbalanced, " per group would suffice.)") else "",
                        "<br> Error degrees of freedom: ", out$df, "</p>")
    }
    HTML(paste0("<div class='well'> <br> <p>The required sample size per group is: </p> <div id='valuetextstyle'>", out$samplesize,"</div> <br> <p> ", if (identical(out$sdp$source, "pilot")) "Expected power: " else "Actual power: ", out$actPower , "</p>", details, " <br> </div>" ))
  })

  # label of the difference input depends on the type of comparison
  observeEvent(input$effects, {
    shinyjs::html(selector = "label[for='diff']", html = if(isTRUE(input$effects))
      "Smallest biologically relevant <br/> difference between treatment effects to detect:" else
      "Smallest biologically relevant <br/> difference between group means to detect:")
  }, ignoreInit = TRUE)

  output$eff_size <- renderUI({
    req(input$diff, input$std)
    sd_info_html(sd_planning(input$std, input$sd_source %||% "large", input$n_pilot), input$diff)
  })
  
  generated_text <- reactive({
    req(input$generate_text > 0)
    input$generate_text
    name <- isolate(input$endpoint_name); unit <- isolate(input$endpoint_unit)
    req(name != "", unit != "")
    out <- out()
    if (identical(out$samplesize, "")) return(NULL)
    compute_statement(list(sl = as.numeric(isolate(input$sl)), m = as.numeric(isolate(input$number_outcomes)),
                           method = out$method, k = out$k, j = out$j, effects = out$effects, G = out$G,
                           power = isolate(input$power), diff = isolate(input$diff), std = out$sdp$s, sdp = out$sdp, prob_below = out$prob_below,
                           name = name, unit = unit, n = out$samplesize, sex = out$sex,
                           interaction = out$interaction, runs = out$runs, df = out$df),
                      input$statement_style %||% 1)
  })

  output$text1 <- renderUI({
    #Copy to clipboard button
    HTML(paste0('<p>', gsub("\n", "<br>", htmltools::htmlEscape(generated_text())), '</p>'))
  })
  output$clip <- renderUI({
    rclipButton("test", "Copy to Clipboard", generated_text(), modal = FALSE, icon = icon("clipboard"))
  })

  session$onSessionEnded(stopApp) #automatically stop when closing browser
}