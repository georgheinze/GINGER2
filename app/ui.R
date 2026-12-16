bootstrapPage(includeCSS("www/style.css"),
                rclipboardSetup(),useShinyjs(), 
                tags$head(
                      HTML('<script async defer src="https://buttons.github.io/buttons.js"></script>
                            <script type="text/javascript" src="nav.js"></script>
                           ')
                ),
                tags$head(HTML('<title> GINGER2 </title>')),
    navbarPage(title = "GINGER2", 
               position = "fixed-top",
               id = "navbar",
               home,
               compute,
               designUI("design"),
               technical,
               help
    ) #end navpage
)# end bootstrappage