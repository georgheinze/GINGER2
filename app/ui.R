bootstrapPage(includeCSS("www/style.css"),
                rclipboardSetup(),useShinyjs(), 
                tags$head(
                      HTML('<script async defer src="https://buttons.github.io/buttons.js"></script>
                            <script type="text/javascript" src="nav.js"></script>
                           ')
                ),
                tags$head(
                          tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = "favicon-32.png"),
                          tags$link(rel = "icon", type = "image/x-icon", href = "favicon.ico"),
                          tags$script(src = "favicon.js"),
                          tags$link(rel = "apple-touch-icon", href = "apple-touch-icon.png")),
    navbarPage(title = tags$span(class = "brand-with-logo",
                             tags$img(src = "GINGER2_logo.png", class = "navbar-logo", alt = "Ginger"),
                             "GINGER2"),
               windowTitle = "GINGER2",
               position = "fixed-top",
               id = "navbar",
               home,
               tabPanel("Power", value = "power",
                        tabsetPanel(id = "power_tabs", type = "pills",
                                    designUI("design"),
                                    compute)),
               precisionUI("precision"),
               technical,
               help
    ) #end navpage
)# end bootstrappage