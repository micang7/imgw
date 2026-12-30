mod_wave_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Estymacja czasu przejścia fali powodziowej"),
    p("Placeholder: analiza korelacji krzyżowej (CCF) między stacją górną a dolną wzdłuż biegu rzeki."),
    uiOutput(ns("placeholder_box"))
  )
}

mod_wave_server <- function(id, pool) {
  moduleServer(id, function(input, output, session) {
    output$placeholder_box <- renderUI({
      wellPanel("Moduł przejścia fali gotowy (wykorzysta kolumnę 'kilometr_biegu_rzeki' z tabeli 'stacje').")
    })
  })
}