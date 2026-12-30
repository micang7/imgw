mod_anomalies_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Detekcja anomalii stanów wód"),
    p("Placeholder: wykrywanie nagłych skoków poziomu wody, zatorów lodowych oraz błędów odczytu czujników."),
    uiOutput(ns("placeholder_box"))
  )
}

mod_anomalies_server <- function(id, pool) {
  moduleServer(id, function(input, output, session) {
    output$placeholder_box <- renderUI({
      wellPanel("Moduł detekcji anomalii gotowy do podpięcia danych z tabeli 'pomiary'.")
    })
  })
}