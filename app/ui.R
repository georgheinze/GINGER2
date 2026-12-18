bootstrapPage(includeCSS("www/style.css"),
                rclipboardSetup(),useShinyjs(), 
                tags$head(
                      HTML('<script async defer src="https://buttons.github.io/buttons.js"></script>
                            <script type="text/javascript" src="nav.js"></script>
                           ')
                ),
                tags$head(
                          tags$link(rel = "icon", type = "image/x-icon", href = "favicon.ico"),
                          tags$link(rel = "apple-touch-icon", href = "apple-touch-icon.png")),
    navbarPage(title = tags$span(class = "brand-with-logo",
                             tags$img(src = "GINGER2_logo.png", class = "navbar-logo", alt = "Ginger"),
                             "GINGER2"),
               windowTitle = "GINGER2",
               position = "fixed-top",
               id = "navbar",
               home,
               compute,
               designUI("design"),
               technical,
               help
    ) #end navpage
)# end bootstrappage