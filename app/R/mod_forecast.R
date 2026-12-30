mod_forecast_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Krótkoterminowa prognoza stanu wód"),
    p("Placeholder: prognozowanie szeregów czasowych (ARIMA / ETS / modele regresyjne na bazie stacji górnych)."),
    uiOutput(ns("placeholder_box"))
  )
}

mod_forecast_server <- function(id, pool) {
  moduleServer(id, function(input, output, session) {
    output$placeholder_box <- renderUI({
      wellPanel("Moduł prognozowania gotowy do podpięcia modeli szeregów czasowych.")
    })
  })
}