mod_anomalies_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Detekcja anomalii stanów i parametrów wód"),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput(
          ns("stacja"),
          "Stacja pomiarowa:",
          choices = c("Ładowanie..." = ""),
          selected = ""
        ),
        selectInput(
          ns("parametr"),
          "Parametr:",
          choices = c(
            "Stan wody (cm)" = "stan_wody",
            "Temperatura wody (°C)" = "temperatura_wody",
            "Przepływ (m³/s)" = "przeplyw"
          ),
          selected = "stan_wody"
        ),
        dateRangeInput(
          ns("zakres_dat"),
          "Zakres dat:",
          start = Sys.Date() - 90,
          end = Sys.Date(),
          language = "pl"
        ),
        sliderInput(
          ns("okno"),
          "Okno kroczące (liczba odczytów):",
          min = 5,
          max = 60,
          value = 14,
          step = 1
        ),
        sliderInput(
          ns("prog_z"),
          "Próg anomalii (|(x - med) / MAD|):",
          min = 1.5,
          max = 6.0,
          value = 3.0,
          step = 0.5
        ),
        numericInput(
          ns("prog_skoku"),
          "Min. skok między kolejnymi odczytami:",
          value = 50,
          min = 0,
          step = 5
        ),
        checkboxInput(
          ns("uwzglednij_stany"),
          "Oznaczaj przekroczenie stanów ostrzegawczych/alarmowych",
          value = TRUE
        ),
        div(
          style = "display: flex; gap: 8px; flex-wrap: wrap;",
          actionButton(ns("resetuj"), "Resetuj", class = "btn-secondary"),
          downloadButton(ns("pobierz_pdf"), "Raport PDF", class = "btn-primary")
        ),
        hr(),
        uiOutput(ns("podsumowanie_anomalii"))
      ),
      mainPanel(
        width = 9,
        uiOutput(ns("komunikat_anomalii")),
        plotlyOutput(ns("wykres_anomalii"), height = "520px")
      )
    )
  )
}

mod_anomalies_server <- function(id, pool) {
  moduleServer(id, function(input, output, session) {
    blad_modulu <- reactiveVal(NULL)

    lista_stacji <- reactive({
      tryCatch(
        dbGetQuery(
          pool,
          "SELECT id_stacji, stacja, rzeka, stan_ostrzegawczy, stan_alarmowy
           FROM stacje
           ORDER BY stacja, id_stacji"
        ),
        error = function(e) {
          blad_modulu(paste("Błąd pobierania listy stacji:", conditionMessage(e)))
          data.frame()
        }
      )
    })

    observeEvent(lista_stacji(), {
      df <- lista_stacji()
      if (nrow(df) == 0) return()

      etykiety <- paste0(
        ifelse(is.na(df$stacja) | !nzchar(df$stacja), df$id_stacji, df$stacja),
        ", ",
        ifelse(is.na(df$rzeka) | !nzchar(df$rzeka), "-", df$rzeka),
        " [",
        df$id_stacji,
        "]"
      )

      wybory <- setNames(df$id_stacji, etykiety)
      obecny <- isolate(input$stacja)
      wybrany <- if (!is.null(obecny) && obecny %in% df$id_stacji) obecny else df$id_stacji[1]

      updateSelectInput(session, "stacja", choices = wybory, selected = wybrany)
    })

    # Przycisk Resetuj: przywraca wyłącznie parametry detekcji
    observeEvent(input$resetuj, {
      updateSliderInput(session, "okno", value = 14)
      updateSliderInput(session, "prog_z", value = 3.0)
      updateNumericInput(session, "prog_skoku", value = 50)
      updateCheckboxInput(session, "uwzglednij_stany", value = TRUE)
    })

    wynik_analizy <- reactive({
      req(input$stacja, nzchar(input$stacja), input$parametr, input$zakres_dat)
      blad_modulu(NULL)

      data_od <- paste0(format(as.Date(input$zakres_dat[1]), "%Y-%m-%d"), " 00:00:00")
      data_do <- paste0(format(as.Date(input$zakres_dat[2]), "%Y-%m-%d"), " 23:59:59")

      pomiary_df <- tryCatch(
        dbGetQuery(
          pool,
          "SELECT data_pomiaru, wartosc
           FROM pomiary
           WHERE id_stacji = $1
             AND parametr = $2
             AND data_pomiaru >= $3::timestamp
             AND data_pomiaru <= $4::timestamp
           ORDER BY data_pomiaru ASC",
          params = list(input$stacja, input$parametr, data_od, data_do)
        ),
        error = function(e) {
          blad_modulu(paste("Błąd pobierania pomiarów:", conditionMessage(e)))
          data.frame()
        }
      )

      if (nrow(pomiary_df) == 0) {
        return(data.frame())
      }

      st_meta <- lista_stacji()
      st_row <- st_meta[st_meta$id_stacji == input$stacja, , drop = FALSE]
      stan_ostrz <- if (nrow(st_row) > 0 && input$parametr == "stan_wody") as.numeric(st_row$stan_ostrzegawczy[1]) else NA_real_
      stan_alarm <- if (nrow(st_row) > 0 && input$parametr == "stan_wody") as.numeric(st_row$stan_alarmowy[1]) else NA_real_

      w <- as.integer(input$okno)
      n <- nrow(pomiary_df)
      y <- as.numeric(pomiary_df$wartosc)
      t <- as.POSIXct(pomiary_df$data_pomiaru)

      med_rol <- rep(NA_real_, n)
      mad_rol <- rep(NA_real_, n)

      for (i in seq_len(n)) {
        idx_start <- max(1L, i - w + 1L)
        okno_vals <- y[idx_start:i]
        med_rol[i] <- stats::median(okno_vals, na.rm = TRUE)
        mad_val <- stats::mad(okno_vals, constant = 1.4826, na.rm = TRUE)
        mad_rol[i] <- if (is.na(mad_val) || mad_val == 0) NA_real_ else mad_val
      }

      z_roboczy <- (y - med_rol) / mad_rol
      skok <- c(NA_real_, diff(y))
      anom_stat <- !is.na(z_roboczy) & (abs(z_roboczy) >= as.numeric(input$prog_z))
      anom_skok <- !is.na(skok) & (abs(skok) >= as.numeric(input$prog_skoku))

      anom_prog <- rep(FALSE, n)
      if (isTRUE(input$uwzglednij_stany) && input$parametr == "stan_wody") {
        if (!is.na(stan_ostrz)) anom_prog <- anom_prog | (y >= stan_ostrz)
        if (!is.na(stan_alarm)) anom_prog <- anom_prog | (y >= stan_alarm)
      }

      powod <- mapply(function(s_stat, s_skok, s_prog, val) {
        przyczyny <- character()
        if (isTRUE(s_stat)) przyczyny <- c(przyczyny, "odch. MAD")
        if (isTRUE(s_skok)) przyczyny <- c(przyczyny, "skok odczytu")
        if (isTRUE(s_prog)) {
          if (!is.na(stan_alarm) && val >= stan_alarm) {
            przyczyny <- c(przyczyny, "stan alarm.")
          } else if (!is.na(stan_ostrz) && val >= stan_ostrz) {
            przyczyny <- c(przyczyny, "stan ostrzeg.")
          }
        }
        if (length(przyczyny) == 0) NA_character_ else paste(przyczyny, collapse = ", ")
      }, anom_stat, anom_skok, anom_prog, y, SIMPLIFY = TRUE)

      data.frame(
        data_pomiaru = t,
        wartosc = y,
        mediana_kroczaca = med_rol,
        skok = skok,
        wynik_mad = round(z_roboczy, 2),
        anomalia = !is.na(powod),
        powod = powod,
        stan_ostrzegawczy = stan_ostrz,
        stan_alarmowy = stan_alarm,
        stringsAsFactors = FALSE
      )
    })

    output$komunikat_anomalii <- renderUI({
      msg <- blad_modulu()
      if (!is.null(msg) && nzchar(msg)) {
        div(class = "alert alert-warning", msg)
      }
    })

    output$podsumowanie_anomalii <- renderUI({
      df <- wynik_analizy()
      if (nrow(df) == 0) {
        return(p("Brak danych dla wybranych kryteriów."))
      }

      n_anom <- sum(df$anomalia, na.rm = TRUE)
      tagList(
        p(strong("Liczba pomiarów: "), nrow(df)),
        p(strong("Wykryte anomalie: "), n_anom),
        p(strong("Udział anomalii: "), sprintf("%.2f%%", 100 * n_anom / nrow(df)))
      )
    })

    output$wykres_anomalii <- renderPlotly({
      df <- wynik_analizy()
      if (nrow(df) == 0) {
        return(
          plot_ly() %>%
            layout(
              title = "Brak pomiarów w wybranym zakresie dat",
              xaxis = list(visible = FALSE),
              yaxis = list(visible = FALSE)
            )
        )
      }

      p <- plot_ly() %>%
        add_trace(
          data = df,
          x = ~data_pomiaru,
          y = ~wartosc,
          type = "scatter",
          mode = "lines",
          name = "Wartość",
          line = list(color = "#2b5c8f", width = 1.6),
          hovertemplate = paste(
            "<b>Data:</b> %{x|%Y-%m-%d %H:%M}<br>",
            "<b>Wartość:</b> %{y}<extra></extra>"
          )
        )

      if (!all(is.na(df$mediana_kroczaca))) {
        p <- p %>%
          add_trace(
            data = df,
            x = ~data_pomiaru,
            y = ~mediana_kroczaca,
            type = "scatter",
            mode = "lines",
            name = "Mediana krocząca",
            line = list(color = "#666666", width = 1.2, dash = "dash"),
            hovertemplate = paste(
              "<b>Data:</b> %{x|%Y-%m-%d %H:%M}<br>",
              "<b>Mediana krocząca:</b> %{y:.2f}<extra></extra>"
            )
          )
      }

      x_range <- range(df$data_pomiaru, na.rm = TRUE)

      if (input$parametr == "stan_wody" && !all(is.na(df$stan_ostrzegawczy))) {
        val_ostrz <- df$stan_ostrzegawczy[1]
        p <- p %>%
          add_trace(
            x = x_range,
            y = c(val_ostrz, val_ostrz),
            type = "scatter",
            mode = "lines",
            name = paste0("Stan ostrzegawczy (", val_ostrz, " cm)"),
            line = list(color = "#fc8d59", width = 1.5, dash = "dot"),
            hoverinfo = "name"
          )
      }

      if (input$parametr == "stan_wody" && !all(is.na(df$stan_alarmowy))) {
        val_alarm <- df$stan_alarmowy[1]
        p <- p %>%
          add_trace(
            x = x_range,
            y = c(val_alarm, val_alarm),
            type = "scatter",
            mode = "lines",
            name = paste0("Stan alarmowy (", val_alarm, " cm)"),
            line = list(color = "#d73027", width = 1.5, dash = "dot"),
            hoverinfo = "name"
          )
      }

      anom_df <- df[df$anomalia, , drop = FALSE]
      if (nrow(anom_df) > 0) {
        anom_df$tooltip <- sprintf(
          "<b>ANOMALIA</b><br>Data: %s<br>Wartość: %s<br>Skok: %s<br>Wynik MAD: %s<br>Powód: %s",
          format(anom_df$data_pomiaru, "%Y-%m-%d %H:%M"),
          anom_df$wartosc,
          ifelse(is.na(anom_df$skok), "-", round(anom_df$skok, 2)),
          ifelse(is.na(anom_df$wynik_mad), "-", anom_df$wynik_mad),
          anom_df$powod
        )

        p <- p %>%
          add_trace(
            data = anom_df,
            x = ~data_pomiaru,
            y = ~wartosc,
            type = "scatter",
            mode = "markers",
            name = "Anomalia",
            marker = list(color = "#d73027", size = 7),
            text = ~tooltip,
            hoverinfo = "text"
          )
      }

      p %>%
        layout(
          title = paste("Szereg czasowy i anomalie —", input$parametr),
          xaxis = list(title = "Data pomiaru"),
          yaxis = list(title = "Wartość"),
          legend = list(orientation = "h", x = 0, y = -0.2),
          hovermode = "closest"
        )
    })

    # Generowanie raportu PDF ze wszystkimi anomaliami (bez zależności od LaTeX)
    output$pobierz_pdf <- downloadHandler(
      filename = function() {
        paste0("raport_anomalii_", input$stacja, "_", input$parametr, "_", Sys.Date(), ".pdf")
      },
      content = function(file) {
        df <- wynik_analizy()
        anom_df <- if (nrow(df) > 0) {
          df[df$anomalia, c("data_pomiaru", "wartosc", "skok", "wynik_mad", "powod"), drop = FALSE]
        } else {
          data.frame()
        }

        st_meta <- lista_stacji()
        st_row <- if (nrow(st_meta) > 0) st_meta[st_meta$id_stacji == input$stacja, , drop = FALSE] else data.frame()

        nazwa_st_czysta <- if (nrow(st_row) > 0 && !is.na(st_row$stacja[1]) && nzchar(st_row$stacja[1])) {
          st_row$stacja[1]
        } else {
          input$stacja
        }
        nazwa_rzeki <- if (nrow(st_row) > 0 && !is.na(st_row$rzeka[1]) && nzchar(st_row$rzeka[1])) {
          st_row$rzeka[1]
        } else {
          "-"
        }
        opis_stacji <- paste0(nazwa_st_czysta, ", ", nazwa_rzeki, " [", input$stacja, "]")

        etykiety_param <- c(
          "stan_wody" = "Stan wody (cm)",
          "temperatura_wody" = "Temperatura wody (°C)",
          "przeplyw" = "Przepływ (m³/s)"
        )
        nazwa_param <- if (input$parametr %in% names(etykiety_param)) {
          etykiety_param[[input$parametr]]
        } else {
          input$parametr
        }

        # Kolorystyka klasyczna: głęboki granat, grafit, jasny szary
        kol_granat <- "#1B365D"
        kol_tekst <- "#22252A"
        kol_muted <- "#5A626A"
        kol_linia <- "#C8D0D8"
        kol_tlo_zebra <- "#F6F8FA"
        kol_karta <- "#FAFBFD"
        kol_czerwony <- "#9E2A2B"

        grDevices::pdf(file, width = 8.27, height = 11.69, encoding = "ISOLatin2")
        on.exit(grDevices::dev.off(), add = TRUE)

        wiersze_na_strone <- 38L
        liczba_stron <- if (nrow(anom_df) == 0) 1L else ceiling(nrow(anom_df) / wiersze_na_strone)

        # Węższa tabela: lewa krawędź 0.08, prawa krawędź 0.92
        tab_left <- 0.08
        tab_right <- 0.92
        col_data <- 0.09
        col_wart <- 0.32
        col_skok <- 0.41
        col_mad  <- 0.51
        col_pow  <- 0.53

        rysuj_strone <- function(nr_strony) {
          par(mar = c(0.5, 0.5, 0.5, 0.5), family = "sans")
          plot.new()
          plot.window(xlim = c(0, 1), ylim = c(0, 1))

          # Tytuł klasyczny (bez paska akcentowego i bez podtytułu)
          text(tab_left, 0.955, "Raport anomalii IMGW",
               adj = c(0, 1), font = 2, cex = 1.25, col = kol_granat)

          # Blok metadanych
          rect(tab_left, 0.855, tab_right, 0.918, col = kol_karta, border = kol_linia, lwd = 0.9)

          text(tab_left + 0.015, 0.902, "Stacja:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
          text(tab_left + 0.085, 0.902, opis_stacji, adj = c(0, 1), font = 2, cex = 0.76, col = kol_tekst)

          text(0.52, 0.902, "Parametr:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
          text(0.61, 0.902, nazwa_param, adj = c(0, 1), font = 1, cex = 0.78, col = kol_tekst)

          text(tab_left + 0.015, 0.875, "Zakres:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
          text(tab_left + 0.095, 0.875, sprintf(
            "od %s do %s",
            format(as.Date(input$zakres_dat[1]), "%Y-%m-%d"),
            format(as.Date(input$zakres_dat[2]), "%Y-%m-%d")
          ), adj = c(0, 1), cex = 0.76, col = kol_tekst)

          text(0.52, 0.875, "Parametry:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
          text(0.61, 0.875, sprintf(
            "okno = %d | MAD >= %.1f | skok >= %s",
            as.integer(input$okno),
            as.numeric(input$prog_z),
            as.character(input$prog_skoku)
          ), adj = c(0, 1), cex = 0.75, col = kol_tekst)

          # Podsumowanie liczby anomalii nad tabelą
          text(tab_left, 0.834, sprintf("Łączna liczba wykrytych anomalii: %d", nrow(anom_df)),
               adj = c(0, 1), font = 2, cex = 0.84, col = kol_czerwony)

          # Nagłówek tabeli
          y_hdr_top <- 0.808
          y_hdr_bot <- 0.780
          rect(tab_left, y_hdr_bot, tab_right, y_hdr_top, col = kol_granat, border = kol_granat)

          text(col_data + 0.008, 0.794, "Data pomiaru", adj = c(0, 0.5), font = 2, cex = 0.74, col = "white")
          text(col_wart,         0.794, "Wartość",      adj = c(1, 0.5), font = 2, cex = 0.74, col = "white")
          text(col_skok,         0.794, "Skok",         adj = c(1, 0.5), font = 2, cex = 0.74, col = "white")
          text(col_mad,          0.794, "MAD",          adj = c(1, 0.5), font = 2, cex = 0.74, col = "white")
          text(col_pow + 0.008,  0.794, "Powód",        adj = c(0, 0.5), font = 2, cex = 0.74, col = "white")

          # Stopka strony
          text(tab_left, 0.032, sprintf("Wygenerowano: %s", format(Sys.time(), "%Y-%m-%d %H:%M", tz = "Europe/Warsaw")),
               adj = c(0, 1), cex = 0.72, col = kol_muted)
          text(tab_right, 0.032, sprintf("Strona %d z %d", nr_strony, liczba_stron),
               adj = c(1, 1), cex = 0.72, col = kol_muted)
        }

        if (nrow(anom_df) == 0) {
          rysuj_strone(1)
          rect(tab_left, 0.716, tab_right, 0.780, col = kol_karta, border = kol_linia, lwd = 0.8)
          text(0.50, 0.748, "Brak wykrytych anomalii dla wybranych kryteriów i zakresu dat.",
               adj = c(0.5, 0.5), font = 3, cex = 0.86, col = kol_muted)
          return()
        }

        for (s in seq_len(liczba_stron)) {
          rysuj_strone(s)
          i_start <- (s - 1L) * wiersze_na_strone + 1L
          i_end <- min(s * wiersze_na_strone, nrow(anom_df))

          y_top <- 0.780
          wys_wiersza <- 0.0195
          idx_wiersza <- 0L

          for (i in i_start:i_end) {
            idx_wiersza <- idx_wiersza + 1L
            row <- anom_df[i, ]
            y_curr_top <- y_top - (idx_wiersza - 1L) * wys_wiersza
            y_curr_bot <- y_curr_top - wys_wiersza
            y_mid <- (y_curr_top + y_curr_bot) / 2

            if (idx_wiersza %% 2L == 0L) {
              rect(tab_left, y_curr_bot, tab_right, y_curr_top, col = kol_tlo_zebra, border = NA)
            }

            skok_str <- if (is.na(row$skok)) "-" else sprintf("%.2f", as.numeric(row$skok))
            mad_str  <- if (is.na(row$wynik_mad)) "-" else sprintf("%.2f", as.numeric(row$wynik_mad))
            pow_str  <- as.character(row$powod)
            czy_alarm <- grepl("stan alarm\\.", pow_str)

            text(col_data + 0.008, y_mid, format(row$data_pomiaru, "%Y-%m-%d %H:%M"),
                 adj = c(0, 0.5), cex = 0.71, col = kol_tekst)
            text(col_wart, y_mid, sprintf("%.2f", as.numeric(row$wartosc)),
                 adj = c(1, 0.5), font = if (czy_alarm) 2 else 1,
                 cex = 0.71, col = if (czy_alarm) "#9E2A2B" else kol_tekst)
            text(col_skok, y_mid, skok_str,
                 adj = c(1, 0.5), cex = 0.71, col = kol_tekst)
            text(col_mad, y_mid, mad_str,
                 adj = c(1, 0.5), cex = 0.71, col = kol_tekst)
            text(col_pow + 0.008, y_mid, pow_str,
                 adj = c(0, 0.5), font = if (czy_alarm) 2 else 1,
                 cex = 0.71, col = if (czy_alarm) "#9E2A2B" else kol_tekst)
          }

          y_tabela_koniec <- y_top - idx_wiersza * wys_wiersza
          segments(tab_left, y_tabela_koniec, tab_right, y_tabela_koniec, col = kol_granat, lwd = 1.0)
        }
      }
    )
  })
}