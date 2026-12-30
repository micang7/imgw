mod_extremes_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Analiza ekstremów i poziomów zwrotu (Q10, Q50, Q100)"),
    p("Placeholder: dopasowanie rozkładu GEV / Pearsona III do rocznych maksimów stanów i przepływów."),
    uiOutput(ns("placeholder_box"))
  )
}

mod_extremes_server <- function(id, pool) {
  moduleServer(id, function(input, output, session) {
    output$placeholder_box <- renderUI({
      wellPanel("Moduł ekstremów gotowy do implementacji obliczeń statystycznych.")
    })
  })
}