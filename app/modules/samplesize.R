# Module UI
samplesizeUI <- function(id) {
  ns <- NS(id)
  sidebarPanel(class="input_class",
  fluidRow(column(9, offset=0, 
            h4("Input parameters")),
            column(3, offset=0, align="right", div(class="flexcontainer", 
                            # action button
                            actionButton(inputId="startHelp", label="Help", class="btn-success")
    ))
  ),
  fluidRow(
    column(
      7, offset = 0,
      div(id="method",
          radioButtons(inputId = "method",
                       label = "Multiplicity correction method:",
                       choices = methods.num,
                       selected = methods.num[1],
                       inline=T)
      )
    ), 
    column(
      3, offset = 0,
      div(id = 'placeholder'))
  ),
  fluidRow(
    column(width = 6, offset = 0,
           div(id="k",
               selectInput("number_groups", "Number of groups:", groups.num))
    )
  ),
  fluidRow(
    column(width = 6, offset = 0,
           div(id="no",
               selectInput("number_outcomes", "Number of outcome variables:", no.num))
    )
  ),
  
  fluidRow(
    column(width = 6, offset = 0,
           div(id="power",
               numericInput("power", "Power in percent", min=1, max=100, value=80))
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
    column(width=3, align="right", offset=0,textOutput("eff_size"))
  ),
  fluidRow(
    column(width = 6, offset = 0,
           div(id="sl",
               selectInput("sl", "Significance level:", alpha.num))
    )
  ), 
  fluidRow(
    column(3,
           actionButton("start", "Calculate ")
    )
  )
  , width=6) #end sidebar panel
}

# Module Server
samplesize <- function(id) {
  moduleServer(
    id,
    function(input, output, session) {
      coef <- reactiveVal(0)
      ns <- session$ns
      observeEvent(input$coef, {
          coef(input$coef)
      })
      observeEvent(input$minus, {
                new <- coef() - 0.01
                updateSliderInput(session, "coef", value = new)
                coef(new)
             })
      observeEvent(input$plus, {
                new <- coef() + 0.01
                updateSliderInput(session, "coef", value = new)
                coef(new)
            })
     return(coef)
    }
  )
}