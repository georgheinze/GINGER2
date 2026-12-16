results <- mainPanel(
  tabsetPanel(type = "pills",id="resultstabset", 
              tabPanel("Parameters",
                       includeHTML("www/parametertab.html")
              ),
              tabPanel("Results and Statement generation",
                       br(),
                      fluidRow(
                         column(width = 12,
                                htmlOutput("valueText")
                         )
                       ),
                      conditionalPanel(
                          condition = "input.start > 0", 
                      fluidRow(
                        HTML(
                         "<br> <p style='padding-left: 10px;'> Here you can generate a standard text to describe the sample size calculation which could be copied and pasted into your proposal.<br>
                                                 For this please provide the name of the outcome variable and its units of measurement: <br>
                                                 </p>"
                       )
                      ),
                       fluidRow(
                         column(
                           5, offset = 0,
                           div(style = "font-size: 13px; padding: 10px 0px; margin:0%",
                               textInput("endpoint_name", label = "Name of outcome variable:")
                           )
                         ),
                         column(
                           5, offset = 0,
                           div(style = "font-size: 13px; padding: 10px 0px; margin:0%",
                               textInput("endpoint_unit", label = "Units of measurement:")
                           )
                         )
                       ), 
                       fluidRow(
                         column(6,
                                selectInput("statement_style", "Statement style:", statement_styles, selected = 1)
                         ),
                         column(6, br(),
                                actionButton("generate_text", "Generate")
                         )
                       ),
                      br(),
                       fluidRow(
                         column(width = 12,
                                conditionalPanel(condition = "input.generate_text > 0 && input.endpoint_name!='' && input.endpoint_unit!=''",
                                    wellPanel(
                                        uiOutput("text1"),
                                        br(),
                                        uiOutput("clip")
                                    )
                                )
                         )
                       )
                      )
              )
  )#end tabsetpanel
  , width=5) #end mainpanel