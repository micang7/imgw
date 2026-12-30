mod_map_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Mapa stacji pomiarowych IMGW"),
    actionButton(ns("test_btn"), "Sprawdź stacje"),
    tableOutput(ns("tabela"))
  )
}

mod_map_server <- function(id, pool) {
  moduleServer(id, function(input, output, session) {
    stations <- eventReactive(input$test_btn, {
      dbGetQuery(pool, "SELECT * FROM stacje LIMIT 20;")
    })

    output$tabela <- renderTable({
      stations()
    })
  })
}