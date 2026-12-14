input <- sidebarPanel(class="well", 
  fluidRow(column(9, offset=0, 
            h4("Input parameters"))
  ),
  fluidRow(
    column(
      6, 
      prettyRadioButtons(
        inputId = "method",
        label = "Multiplicity correction method:", 
        choices = methods.num,
        inline = TRUE, fill = TRUE)
      ),
    column(6, 
      div(uiOutput("group_comparisons"), style="min-height: 100px;"),
      )
  ),
  fluidRow(
    column(width = 12, offset = 0,
           div(id="effectsdiv",
               prettyCheckbox("effects", "Compare treatment effects between strata (each stratum has a treated and a control group)",
                              value = FALSE, shape = "square", fill = TRUE)
           )
    )
  ),
  fluidRow(
    column(width = 6, offset = 0,
           div(id="k",
               conditionalPanel(condition = "!input.effects",
                 selectInput("number_groups", "Number of groups:", groups.num)
               ),
               conditionalPanel(condition = "input.effects",
                 selectInput("number_strata", "Number of strata (2 groups each):", strata.num)
               )
           )
    ), 
    column(width = 6, offset = 0,
           div(id="no",
               selectInput("number_outcomes", "Number of outcome variables:", no.num))
    )
  ),
  fluidRow(
    column(width = 6, offset = 0,
           div(id="sexdiv",
               prettyCheckbox("sex", "Both sexes are considered, sex is a covariate in the analysis",
                              value = FALSE, shape = "square", fill = TRUE),
               conditionalPanel(condition = "input.sex",
                 prettyCheckbox("sex_int", "Sex-by-group interaction is included in the analysis",
                                value = FALSE, shape = "square", fill = TRUE)
               )
           )
    ),
    column(width = 6, offset = 0,
           div(id="runs",
               selectInput("number_runs", "Number of replication runs:", runs.num, selected = 1))
    )
  ),
  fluidRow(
    column(width = 6, offset = 0,
           div(id="diff",
                 numericInput("diff", HTML("Smallest biologically relevant <br/> difference between group means to detect:"), 3, min=0)
               )
    )
  ),
  fluidRow(
    column(width = 6, offset = 0,
           div(id="sd",
               numericInput("std", HTML("Standard deviation within groups:"), 2, min=0)
           )
    ), 
    column(width=3, align="right", offset=0,uiOutput("eff_size"))
  ),
  fluidRow(
    column(width = 6, offset = 0,
           div(id="power",
               numericInput("power", "Power in percent", min=1, max=100, value=80))
    ),
    column(width = 6, offset = 0,
           div(id="sl",
               numericInput("sl", "Significance level:", value = 0.05,
                            min = 0.001, max = 0.2, step = 0.005))
    )
  ), 
  fluidRow(
    column(3,
           actionButton("start", "Calculate ")
    ), 
    column(3,
           actionButton("refresh", "Refresh ")
    )
  )
  , width=6) #end sidebar panel