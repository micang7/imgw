library(shiny)
library(DBI)
library(RPostgres)
library(pool)
library(leaflet)
library(dplyr)
library(plotly)

pool <- dbPool(
  RPostgres::Postgres(),
  host     = Sys.getenv("DB_HOST"),
  port     = as.integer(Sys.getenv("DB_PORT")),
  dbname   = Sys.getenv("DB_NAME"),
  user     = Sys.getenv("DB_USER"),
  password = Sys.getenv("DB_PSWD"),
  sslmode  = "require"
)

onStop(function() {
  poolClose(pool)
})

ui <- navbarPage(
  title = "Monitor Stanu Wód IMGW",
  id = "main_nav",
  tabPanel("Mapa stacji", mod_map_ui("mapa")),
  tabPanel("Detekcja anomalii", mod_anomalies_ui("anomalie")),
  tabPanel("Ekstrema i poziomy zwrotu", mod_extremes_ui("ekstrema")),
  tabPanel("Czas przejścia fali", mod_wave_ui("fala")),
  tabPanel("Prognoza stanu wód", mod_forecast_ui("prognoza"))
)

server <- function(input, output, session) {
  mod_map_server("mapa", pool)
  mod_anomalies_server("anomalie", pool)
  mod_extremes_server("ekstrema", pool)
  mod_wave_server("fala", pool)
  mod_forecast_server("prognoza", pool)
}

shinyApp(ui = ui, server = server)