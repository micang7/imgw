wyodrebnij_nazwe_rzeki <- function(x) {
  x_chr <- as.character(x)
  ifelse(
    is.na(x_chr) | !nzchar(trimws(x_chr)),
    NA_character_,
    trimws(sub("\\s*\\([0-9]+\\)\\s*$", "", trimws(x_chr)))
  )
}

mod_map_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Mapa stacji pomiarowych IMGW"),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput(
          ns("wojewodztwo"),
          "Województwo:",
          choices = c("Wszystkie" = "ALL"),
          selected = "ALL"
        ),
        selectInput(
          ns("rzeka"),
          "Rzeka:",
          choices = c("Wszystkie" = "ALL"),
          selected = "ALL"
        ),
        textInput(
          ns("szukaj"),
          "Szukaj stacji lub ID:",
          placeholder = "np. CHAŁUPKI lub 149180020"
        ),
        checkboxInput(
          ns("tylko_z_koordynatami"),
          "Tylko stacje z poprawnymi współrzędnymi",
          value = TRUE
        ),
        checkboxInput(
          ns("pobierz_stany"),
          "Dołącz ostatni pomiar stanu wody",
          value = FALSE
        ),
        actionButton(ns("odswiez"), "Odśwież dane", class = "btn-primary"),
        hr(),
        uiOutput(ns("podsumowanie"))
      ),
      mainPanel(
        width = 9,
        uiOutput(ns("komunikat_bledu")),
        leafletOutput(ns("mapa"), height = "620px")
      )
    )
  )
}

mod_map_server <- function(id, pool) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    blad_db <- reactiveVal(NULL)

    dane_bazowe <- reactive({
      input$odswiez
      blad_db(NULL)

      stacje_df <- tryCatch(
        dbGetQuery(pool, "
          SELECT
            id_stacji,
            kod_hydro,
            stacja,
            rzeka,
            wojewodztwo,
            lon,
            lat,
            rok_zalozenia_stacji,
            rzedna_zerawodowskazu,
            kilometr_biegu_rzeki,
            stan_alarmowy,
            stan_ostrzegawczy
          FROM stacje
        "),
        error = function(e) {
          blad_db(paste("Błąd pobierania stacji:", conditionMessage(e)))
          data.frame()
        }
      )

      if (nrow(stacje_df) == 0) {
        return(data.frame(
          id_stacji = character(),
          kod_hydro = character(),
          stacja = character(),
          rzeka = character(),
          rzeka_nazwa = character(),
          wojewodztwo = character(),
          lon = numeric(),
          lat = numeric(),
          rok_zalozenia_stacji = integer(),
          rzedna_zerawodowskazu = numeric(),
          kilometr_biegu_rzeki = numeric(),
          stan_alarmowy = numeric(),
          stan_ostrzegawczy = numeric(),
          ostatni_stan_wody = numeric(),
          data_ostatniego_pomiaru = as.POSIXct(character()),
          status_hydro = character(),
          kolor_punktu = character(),
          stringsAsFactors = FALSE
        ))
      }

      stacje_df <- stacje_df %>%
        mutate(
          rzeka_nazwa = wyodrebnij_nazwe_rzeki(rzeka),
          lon = as.numeric(lon),
          lat = as.numeric(lat),
          stan_alarmowy = as.numeric(stan_alarmowy),
          stan_ostrzegawczy = as.numeric(stan_ostrzegawczy)
        )

      if (isTRUE(input$pobierz_stany)) {
        ostatnie_stany <- tryCatch(
          withProgress(message = "Pobieranie ostatnich stanów wody...", value = 0.5, {
            dbGetQuery(pool, "
              SELECT DISTINCT ON (id_stacji)
                id_stacji,
                wartosc AS ostatni_stan_wody,
                data_pomiaru AS data_ostatniego_pomiaru
              FROM pomiary
              WHERE parametr = 'stan_wody'
              ORDER BY id_stacji, data_pomiaru DESC
            ")
          }),
          error = function(e) {
            blad_db(paste("Błąd pobierania ostatnich stanów wody:", conditionMessage(e)))
            data.frame(
              id_stacji = character(),
              ostatni_stan_wody = numeric(),
              data_ostatniego_pomiaru = as.POSIXct(character()),
              stringsAsFactors = FALSE
            )
          }
        )

        stacje_df <- stacje_df %>%
          left_join(ostatnie_stany, by = "id_stacji")
      } else {
        stacje_df <- stacje_df %>%
          mutate(
            ostatni_stan_wody = NA_real_,
            data_ostatniego_pomiaru = as.POSIXct(NA)
          )
      }

      stacje_df %>%
        mutate(
          ostatni_stan_wody = as.numeric(ostatni_stan_wody),
          status_hydro = case_when(
            !is.na(ostatni_stan_wody) & !is.na(stan_alarmowy) & ostatni_stan_wody >= stan_alarmowy ~ "Alarmowy",
            !is.na(ostatni_stan_wody) & !is.na(stan_ostrzegawczy) & ostatni_stan_wody >= stan_ostrzegawczy ~ "Ostrzegawczy",
            !is.na(ostatni_stan_wody) ~ "Normalny",
            TRUE ~ "Brak danych"
          ),
          kolor_punktu = case_when(
            status_hydro == "Alarmowy" ~ "#d73027",
            status_hydro == "Ostrzegawczy" ~ "#fc8d59",
            status_hydro == "Normalny" ~ "#1a9850",
            TRUE ~ "#7f7f7f"
          )
        )
    })

    output$komunikat_bledu <- renderUI({
      msg <- blad_db()
      if (!is.null(msg) && nzchar(msg)) {
        div(class = "alert alert-warning", msg)
      }
    })

    observeEvent(dane_bazowe(), {
      df <- dane_bazowe()
      if (nrow(df) == 0) return()

      woj <- df %>%
        filter(!is.na(wojewodztwo), wojewodztwo != "") %>%
        distinct(wojewodztwo) %>%
        arrange(wojewodztwo) %>%
        pull(wojewodztwo)

      rzeki <- df %>%
        filter(!is.na(rzeka_nazwa), rzeka_nazwa != "") %>%
        distinct(rzeka_nazwa) %>%
        arrange(rzeka_nazwa) %>%
        pull(rzeka_nazwa)

      wybrane_woj <- isolate(input$wojewodztwo)
      wybrana_rzeka <- isolate(input$rzeka)

      updateSelectInput(
        session,
        "wojewodztwo",
        choices = c("Wszystkie" = "ALL", setNames(woj, woj)),
        selected = if (!is.null(wybrane_woj) && wybrane_woj %in% woj) wybrane_woj else "ALL"
      )

      updateSelectInput(
        session,
        "rzeka",
        choices = c("Wszystkie" = "ALL", setNames(rzeki, rzeki)),
        selected = if (!is.null(wybrana_rzeka) && wybrana_rzeka %in% rzeki) wybrana_rzeka else "ALL"
      )
    })

    stacje_filtrowane <- reactive({
      df <- dane_bazowe()
      if (nrow(df) == 0) return(df)

      if (isTRUE(input$tylko_z_koordynatami)) {
        df <- df %>%
          filter(
            !is.na(lon), !is.na(lat),
            lon >= 14.0, lon <= 24.5,
            lat >= 49.0, lat <= 55.0
          )
      }

      if (!is.null(input$wojewodztwo) && input$wojewodztwo != "ALL") {
        df <- df %>% filter(wojewodztwo == input$wojewodztwo)
      }

      if (!is.null(input$rzeka) && input$rzeka != "ALL") {
        df <- df %>% filter(rzeka_nazwa == input$rzeka)
      }

      if (!is.null(input$szukaj) && nzchar(trimws(input$szukaj))) {
        q <- tolower(trimws(input$szukaj))
        df <- df %>%
          filter(
            startsWith(tolower(coalesce(stacja, "")), q) |
              startsWith(tolower(coalesce(id_stacji, "")), q)
          )
      }

      df
    })

    output$podsumowanie <- renderUI({
      df <- stacje_filtrowane()
      n_alarm <- sum(df$status_hydro == "Alarmowy", na.rm = TRUE)
      n_ostrz <- sum(df$status_hydro == "Ostrzegawczy", na.rm = TRUE)

      tagList(
        p(strong("Liczba stacji na mapie: "), nrow(df)),
        p(strong("Stan ostrzegawczy: "), n_ostrz),
        p(strong("Stan alarmowy: "), n_alarm)
      )
    })

    output$mapa <- renderLeaflet({
      leaflet() %>%
        addTiles() %>%
        setView(lng = 19.1451, lat = 51.9194, zoom = 6)
    })

    observeEvent(stacje_filtrowane(), {
      df <- stacje_filtrowane()
      proxy <- leafletProxy(ns("mapa"), session = session) %>%
        clearGroup("stacje_hydro")

      if (nrow(df) == 0) {
        return()
      }

      popup_html <- sprintf(
        "<strong>%s</strong> (ID: %s)<br/>
         Rzeka: %s<br/>
         Województwo: %s<br/>
         Kilometr rzeki: %s km<br/>
         Ostatni stan wody: %s cm (%s)<br/>
         Stan ostrzegawczy / alarmowy: %s / %s cm",
        coalesce(df$stacja, "-"),
        df$id_stacji,
        coalesce(df$rzeka_nazwa, coalesce(df$rzeka, "-")),
        coalesce(df$wojewodztwo, "-"),
        ifelse(is.na(df$kilometr_biegu_rzeki), "-", as.character(df$kilometr_biegu_rzeki)),
        ifelse(is.na(df$ostatni_stan_wody), "-", as.character(df$ostatni_stan_wody)),
        ifelse(is.na(df$data_ostatniego_pomiaru), "-", format(df$data_ostatniego_pomiaru, "%Y-%m-%d %H:%M")),
        ifelse(is.na(df$stan_ostrzegawczy), "-", as.character(df$stan_ostrzegawczy)),
        ifelse(is.na(df$stan_alarmowy), "-", as.character(df$stan_alarmowy))
      )

      etykiety <- paste0(
        coalesce(df$stacja, "-"),
        ", ",
        coalesce(df$rzeka_nazwa, coalesce(df$rzeka, "-"))
      )

      proxy %>%
        addCircleMarkers(
          data = df,
          lng = ~lon,
          lat = ~lat,
          group = "stacje_hydro",
          layerId = ~id_stacji,
          radius = 6,
          color = "#222222",
          weight = 1,
          opacity = 1,
          fillColor = ~kolor_punktu,
          fillOpacity = 0.85,
          popup = popup_html,
          label = etykiety
        )
    })
  })
}