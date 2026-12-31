wyodrebnij_nazwe_rzeki_fala <- function(x) {
  x_chr <- as.character(x)
  ifelse(
    is.na(x_chr) | !nzchar(trimws(x_chr)),
    NA_character_,
    trimws(sub("\\s*\\([0-9]+\\)\\s*$", "", trimws(x_chr)))
  )
}

mod_wave_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Estymacja czasu przejścia fali powodziowej"),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput(
          ns("rzeka"),
          "Rzeka:",
          choices = c("Ładowanie..." = ""),
          selected = ""
        ),
        selectInput(
          ns("stacja_gorna"),
          "Stacja górna (źródłowa):",
          choices = c("Wybierz rzekę" = ""),
          selected = ""
        ),
        selectInput(
          ns("stacja_dolna"),
          "Stacja dolna (docelowa):",
          choices = c("Wybierz rzekę" = ""),
          selected = ""
        ),
        selectInput(
          ns("parametr"),
          "Parametr:",
          choices = c(
            "Stan wody (cm)" = "stan_wody",
            "Przepływ (m³/s)" = "przeplyw"
          ),
          selected = "stan_wody"
        ),
        dateRangeInput(
          ns("zakres_dat"),
          "Zakres dat:",
          start = Sys.Date() - 180,
          end = Sys.Date(),
          language = "pl"
        ),
        selectInput(
          ns("krok"),
          "Krok siatki czasowej:",
          choices = c(
            "1 dzień (dane dobowe / historyczne)" = "day",
            "1 godzina (dane bieżące z API)" = "hour"
          ),
          selected = "day"
        ),
        sliderInput(
          ns("max_lag"),
          "Maksymalne opóźnienie (liczba kroków):",
          min = 1,
          max = 30,
          value = 14,
          step = 1
        ),
        checkboxInput(
          ns("uzyj_roznic"),
          "Analiza na przyrostach (usuwa trend)",
          value = TRUE
        ),
        div(
          style = "display: flex; gap: 8px; flex-wrap: wrap;",
          actionButton(ns("resetuj"), "Resetuj", class = "btn-secondary"),
          downloadButton(ns("pobierz_pdf"), "Raport PDF", class = "btn-primary")
        ),
        hr(),
        uiOutput(ns("podsumowanie_fali"))
      ),
      mainPanel(
        width = 9,
        uiOutput(ns("komunikat_fali")),
        plotlyOutput(ns("wykres_ccf"), height = "340px"),
        hr(),
        plotlyOutput(ns("wykres_przebieg"), height = "360px")
      )
    )
  )
}

mod_wave_server <- function(id, pool) {
  moduleServer(id, function(input, output, session) {
    blad_modulu <- reactiveVal(NULL)

    lista_stacji <- reactive({
      tryCatch(
        dbGetQuery(
          pool,
          "SELECT id_stacji, stacja, rzeka, kilometr_biegu_rzeki
           FROM stacje
           ORDER BY rzeka, kilometr_biegu_rzeki DESC NULLS LAST, stacja"
        ) %>%
          mutate(
            rzeka_nazwa = wyodrebnij_nazwe_rzeki_fala(rzeka),
            kilometr_biegu_rzeki = as.numeric(kilometr_biegu_rzeki)
          ),
        error = function(e) {
          blad_modulu(paste("Błąd pobierania listy stacji:", conditionMessage(e)))
          data.frame()
        }
      )
    })

    # Wypełnienie listy rzek (tylko rzeki z co najmniej 2 stacjami)
    observeEvent(lista_stacji(), {
      df <- lista_stacji()
      if (nrow(df) == 0) return()

      rzeki_z_parami <- df %>%
        filter(!is.na(rzeka_nazwa), rzeka_nazwa != "") %>%
        group_by(rzeka_nazwa) %>%
        summarise(n_st = n_distinct(id_stacji), .groups = "drop") %>%
        filter(n_st >= 2L) %>%
        arrange(rzeka_nazwa) %>%
        pull(rzeka_nazwa)

      if (length(rzeki_z_parami) == 0) return()

      obecna <- isolate(input$rzeka)
      wybrana <- if (!is.null(obecna) && obecna %in% rzeki_z_parami) {
        obecna
      } else if ("Wisła" %in% rzeki_z_parami) {
        "Wisła"
      } else {
        rzeki_z_parami[1]
      }

      updateSelectInput(
        session,
        "rzeka",
        choices = setNames(rzeki_z_parami, rzeki_z_parami),
        selected = wybrana
      )
    })

    # Aktualizacja stacji górnej i dolnej po zmianie rzeki
    observeEvent(input$rzeka, {
      req(input$rzeka, nzchar(input$rzeka))
      df <- lista_stacji() %>%
        filter(rzeka_nazwa == input$rzeka) %>%
        arrange(desc(kilometr_biegu_rzeki), stacja, id_stacji)

      if (nrow(df) < 2L) return()

      etykiety <- paste0(
        ifelse(is.na(df$stacja) | !nzchar(df$stacja), df$id_stacji, df$stacja),
        ifelse(
          is.na(df$kilometr_biegu_rzeki),
          "",
          sprintf(" (%.1f km)", df$kilometr_biegu_rzeki)
        ),
        " [", df$id_stacji, "]"
      )

      wybory <- setNames(df$id_stacji, etykiety)
      domyslna_gorna <- df$id_stacji[1]
      domyslna_dolna <- df$id_stacji[min(2L, nrow(df))]

      updateSelectInput(session, "stacja_gorna", choices = wybory, selected = domyslna_gorna)
      updateSelectInput(session, "stacja_dolna", choices = wybory, selected = domyslna_dolna)
    })

    # Przycisk Resetuj: przywraca parametry analizy (bez zmiany rzeki i stacji)
    observeEvent(input$resetuj, {
      updateSelectInput(session, "parametr", selected = "stan_wody")
      updateSelectInput(session, "krok", selected = "day")
      updateSliderInput(session, "max_lag", value = 14)
      updateCheckboxInput(session, "uzyj_roznic", value = TRUE)
    })

    wynik_fali <- reactive({
      req(
        input$stacja_gorna, nzchar(input$stacja_gorna),
        input$stacja_dolna, nzchar(input$stacja_dolna),
        input$parametr, input$zakres_dat, input$krok
      )
      blad_modulu(NULL)

      if (input$stacja_gorna == input$stacja_dolna) {
        blad_modulu("Wybierz dwie różne stacje (górną i dolną).")
        return(NULL)
      }

      data_od <- paste0(format(as.Date(input$zakres_dat[1]), "%Y-%m-%d"), " 00:00:00")
      data_do <- paste0(format(as.Date(input$zakres_dat[2]), "%Y-%m-%d"), " 23:59:59")

      pobierz_szereg <- function(id_st) {
        tryCatch(
          dbGetQuery(
            pool,
            "SELECT data_pomiaru, wartosc
             FROM pomiary
             WHERE id_stacji = $1
               AND parametr = $2
               AND data_pomiaru >= $3::timestamp
               AND data_pomiaru <= $4::timestamp
             ORDER BY data_pomiaru ASC",
            params = list(id_st, input$parametr, data_od, data_do)
          ),
          error = function(e) {
            blad_modulu(paste("Błąd pobierania danych:", conditionMessage(e)))
            data.frame()
          }
        )
      }

      df_g_raw <- pobierz_szereg(input$stacja_gorna)
      df_d_raw <- pobierz_szereg(input$stacja_dolna)

      if (nrow(df_g_raw) == 0 || nrow(df_d_raw) == 0) {
        return(NULL)
      }

      klucz_czasu <- function(dt_vec, krok) {
        dt <- as.POSIXct(dt_vec, tz = "Europe/Warsaw")
        if (krok == "hour") {
          as.POSIXct(format(dt, "%Y-%m-%d %H:00:00"), tz = "Europe/Warsaw")
        } else {
          as.POSIXct(format(dt, "%Y-%m-%d 00:00:00"), tz = "Europe/Warsaw")
        }
      }

      df_g <- df_g_raw %>%
        mutate(t = klucz_czasu(data_pomiaru, input$krok), gorna = as.numeric(wartosc)) %>%
        group_by(t) %>%
        summarise(gorna = mean(gorna, na.rm = TRUE), .groups = "drop")

      df_d <- df_d_raw %>%
        mutate(t = klucz_czasu(data_pomiaru, input$krok), dolna = as.numeric(wartosc)) %>%
        group_by(t) %>%
        summarise(dolna = mean(dolna, na.rm = TRUE), .groups = "drop")

      wspolne <- inner_join(df_g, df_d, by = "t") %>%
        arrange(t) %>%
        filter(!is.na(gorna), !is.na(dolna))

      if (nrow(wspolne) < 5L) {
        blad_modulu("Za mało wspólnych punktów czasowych między stacjami (wymagane min. 5).")
        return(NULL)
      }

      max_lag <- min(as.integer(input$max_lag), nrow(wspolne) - 2L)
      if (max_lag < 1L) {
        blad_modulu("Zbyt krótki wspólny szereg czasowy dla wybranego opóźnienia.")
        return(NULL)
      }

      if (isTRUE(input$uzyj_roznic)) {
        xg <- diff(wspolne$gorna)
        xd <- diff(wspolne$dolna)
      } else {
        xg <- wspolne$gorna
        xd <- wspolne$dolna
      }

      n_s <- length(xg)
      lagi <- seq.int(0L, min(max_lag, n_s - 2L))
      korelacje <- sapply(lagi, function(k) {
        if (k == 0L) {
          suppressWarnings(stats::cor(xg, xd, use = "complete.obs"))
        } else {
          suppressWarnings(stats::cor(xg[1:(n_s - k)], xd[(k + 1):n_s], use = "complete.obs"))
        }
      })

      ccf_df <- data.frame(
        lag = lagi,
        korelacja = as.numeric(korelacje),
        stringsAsFactors = FALSE
      ) %>%
        filter(!is.na(korelacja))

      if (nrow(ccf_df) == 0) {
        blad_modulu("Nie udało się obliczyć korelacji (np. stałe wartości w wybranym okresie).")
        return(NULL)
      }

      idx_best <- which.max(ccf_df$korelacja)[1]
      best_lag <- ccf_df$lag[idx_best]
      best_cor <- ccf_df$korelacja[idx_best]

      st_meta <- lista_stacji()
      km_g <- st_meta$kilometr_biegu_rzeki[st_meta$id_stacji == input$stacja_gorna][1]
      km_d <- st_meta$kilometr_biegu_rzeki[st_meta$id_stacji == input$stacja_dolna][1]
      dystans_km <- if (!is.na(km_g) && !is.na(km_d)) abs(km_g - km_d) else NA_real_

      czas_godz <- if (input$krok == "hour") best_lag else best_lag * 24
      predkosc_kmh <- if (!is.na(dystans_km) && czas_godz > 0) dystans_km / czas_godz else NA_real_

      shift_sec <- if (input$krok == "hour") best_lag * 3600 else best_lag * 86400
      df_shift <- wspolne %>%
        transmute(
          t_przes = t + shift_sec,
          gorna_przes = gorna
        )

      list(
        wspolne = wspolne,
        df_shift = df_shift,
        ccf_df = ccf_df,
        best_lag = best_lag,
        best_cor = best_cor,
        czas_godz = czas_godz,
        dystans_km = dystans_km,
        predkosc_kmh = predkosc_kmh,
        km_g = km_g,
        km_d = km_d,
        krok = input$krok
      )
    })

    output$komunikat_fali <- renderUI({
      msg <- blad_modulu()
      if (!is.null(msg) && nzchar(msg)) {
        div(class = "alert alert-warning", msg)
      }
    })

    output$podsumowanie_fali <- renderUI({
      res <- wynik_fali()
      if (is.null(res)) {
        return(p("Brak wyników dla wybranych ustawień."))
      }

      jednostka_lag <- if (res$krok == "hour") "godz." else "dni"
      dystans_txt <- if (is.na(res$dystans_km)) "-" else sprintf("%.1f km", res$dystans_km)
      predkosc_txt <- if (is.na(res$predkosc_kmh)) {
        "-"
      } else {
        sprintf("%.2f km/h", res$predkosc_kmh)
      }

      tagList(
        p(strong("Wspólnych punktów: "), nrow(res$wspolne)),
        p(strong("Estymowany czas przejścia: "), sprintf("%d %s", res$best_lag, jednostka_lag)),
        p(strong("Maksymalna korelacja: "), sprintf("%.3f", res$best_cor)),
        p(strong("Odległość: "), dystans_txt),
        p(strong("Średnia prędkość fali: "), predkosc_txt)
      )
    })

    output$wykres_ccf <- renderPlotly({
      res <- wynik_fali()
      if (is.null(res)) {
        return(
          plot_ly() %>%
            layout(
              title = "Brak danych do obliczenia korelacji krzyżowej (CCF)",
              xaxis = list(visible = FALSE),
              yaxis = list(visible = FALSE)
            )
        )
      }

      jednostka <- if (res$krok == "hour") "godziny" else "dni"
      ccf_df <- res$ccf_df
      kolory <- ifelse(ccf_df$lag == res$best_lag, "#d73027", "#2b5c8f")

      plot_ly(
        data = ccf_df,
        x = ~lag,
        y = ~korelacja,
        type = "bar",
        name = "CCF",
        marker = list(color = kolory),
        hovertemplate = paste0(
          "<b>Opóźnienie:</b> %{x} ", jednostka, "<br>",
          "<b>Korelacja:</b> %{y:.3f}<extra></extra>"
        )
      ) %>%
        layout(
          title = sprintf(
            "Korelacja krzyżowa (CCF) — maksimum przy opóźnieniu %d %s (r = %.3f)",
            res$best_lag,
            if (res$krok == "hour") "godz." else "dni",
            res$best_cor
          ),
          xaxis = list(title = paste0("Opóźnienie k [", jednostka, "]"), dtick = 1),
          yaxis = list(title = "Współczynnik korelacji r", range = c(-1, 1)),
          showlegend = FALSE
        )
    })

    output$wykres_przebieg <- renderPlotly({
      res <- wynik_fali()
      if (is.null(res)) {
        return(
          plot_ly() %>%
            layout(
              title = "Brak danych do wyświetlenia przebiegu fali",
              xaxis = list(visible = FALSE),
              yaxis = list(visible = FALSE)
            )
        )
      }

      jednostka_lag <- if (res$krok == "hour") "godz." else "dni"

      plot_ly() %>%
        add_trace(
          data = res$wspolne,
          x = ~t,
          y = ~gorna,
          type = "scatter",
          mode = "lines",
          name = "Stacja górna",
          line = list(color = "#1f78b4", width = 1.6),
          hovertemplate = "<b>Stacja górna</b><br>%{x|%Y-%m-%d %H:%M}<br>Wartość: %{y:.2f}<extra></extra>"
        ) %>%
        add_trace(
          data = res$wspolne,
          x = ~t,
          y = ~dolna,
          type = "scatter",
          mode = "lines",
          name = "Stacja dolna",
          line = list(color = "#d73027", width = 1.6),
          hovertemplate = "<b>Stacja dolna</b><br>%{x|%Y-%m-%d %H:%M}<br>Wartość: %{y:.2f}<extra></extra>"
        ) %>%
        add_trace(
          data = res$df_shift,
          x = ~t_przes,
          y = ~gorna_przes,
          type = "scatter",
          mode = "lines",
          name = sprintf("Stacja górna (+%d %s)", res$best_lag, jednostka_lag),
          line = list(color = "#33a02c", width = 1.4, dash = "dash"),
          hovertemplate = "<b>Górna (przesunięta)</b><br>%{x|%Y-%m-%d %H:%M}<br>Wartość: %{y:.2f}<extra></extra>"
        ) %>%
        layout(
          title = "Porównanie przebiegu fali między stacją górną a dolną",
          xaxis = list(title = "Data pomiaru"),
          yaxis = list(title = "Wartość"),
          legend = list(orientation = "h", x = 0, y = -0.2),
          hovermode = "closest"
        )
    })

    # Raport PDF spójny stylistycznie z modułami 2 i 3
    output$pobierz_pdf <- downloadHandler(
      filename = function() {
        paste0(
          "raport_fali_",
          input$stacja_gorna, "_",
          input$stacja_dolna, "_",
          input$parametr, "_",
          Sys.Date(), ".pdf"
        )
      },
      content = function(file) {
        res <- wynik_fali()
        st_meta <- lista_stacji()

        opis_st <- function(id_st) {
          r <- st_meta[st_meta$id_stacji == id_st, , drop = FALSE]
          if (nrow(r) == 0) return(id_st)
          nazwa <- ifelse(is.na(r$stacja[1]) | !nzchar(r$stacja[1]), id_st, r$stacja[1])
          km_txt <- if (is.na(r$kilometr_biegu_rzeki[1])) "" else sprintf(" (%.1f km)", r$kilometr_biegu_rzeki[1])
          paste0(nazwa, km_txt, " [", id_st, "]")
        }

        etykiety_param <- c(
          "stan_wody" = "Stan wody (cm)",
          "przeplyw" = "Przepływ (m³/s)"
        )
        nazwa_param <- if (input$parametr %in% names(etykiety_param)) {
          etykiety_param[[input$parametr]]
        } else {
          input$parametr
        }

        kol_granat <- "#1B365D"
        kol_tekst <- "#22252A"
        kol_muted <- "#5A626A"
        kol_linia <- "#C8D0D8"
        kol_karta <- "#FAFBFD"

        grDevices::pdf(file, width = 8.27, height = 11.69, encoding = "ISOLatin2")
        on.exit(grDevices::dev.off(), add = TRUE)

        tab_left <- 0.08
        tab_right <- 0.92

        # Górna warstwa tekstowa (tytuł, ramka z parametrami, metryki, stopka)
        par(fig = c(0, 1, 0, 1), mar = c(0.5, 0.5, 0.5, 0.5), family = "sans")
        plot.new()
        plot.window(xlim = c(0, 1), ylim = c(0, 1))

        text(tab_left, 0.962, "Raport estymacji czasu przejścia fali IMGW",
             adj = c(0, 1), font = 2, cex = 1.25, col = kol_granat)

        # Ramka z parametrami: 4 linie zgodnie ze specyfikacją
        rect(tab_left, 0.808, tab_right, 0.924, col = kol_karta, border = kol_linia, lwd = 0.9)

        text(tab_left + 0.015, 0.902, "Rzeka:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
        text(tab_left + 0.11,  0.902, as.character(input$rzeka), adj = c(0, 1), font = 2, cex = 0.76, col = kol_tekst)

        text(0.52, 0.902, "Parametr:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
        text(0.62, 0.902, nazwa_param, adj = c(0, 1), cex = 0.76, col = kol_tekst)

        text(tab_left + 0.015, 0.876, "Zakres:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
        text(tab_left + 0.11, 0.876, sprintf(
          "od %s do %s",
          format(as.Date(input$zakres_dat[1]), "%Y-%m-%d"),
          format(as.Date(input$zakres_dat[2]), "%Y-%m-%d")
        ), adj = c(0, 1), cex = 0.74, col = kol_tekst)

        text(0.52, 0.876, "Krok / tryb:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
        text(0.62, 0.876, sprintf(
          "%s | %s",
          if (input$krok == "hour") "1 godzina" else "1 dzień",
          if (isTRUE(input$uzyj_roznic)) "przyrosty" else "wartości"
        ), adj = c(0, 1), cex = 0.74, col = kol_tekst)

        text(tab_left + 0.015, 0.852, "St. górna:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
        text(tab_left + 0.11,  0.852, opis_st(input$stacja_gorna), adj = c(0, 1), cex = 0.74, col = kol_tekst)

        text(tab_left + 0.015, 0.828, "St. dolna:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
        text(tab_left + 0.11,  0.828, opis_st(input$stacja_dolna), adj = c(0, 1), cex = 0.74, col = kol_tekst)

        text(tab_left, 0.032, sprintf("Wygenerowano: %s", format(Sys.time(), "%Y-%m-%d %H:%M", tz = "Europe/Warsaw")),
             adj = c(0, 1), cex = 0.72, col = kol_muted)
        text(tab_right, 0.032, "Strona 1 z 1", adj = c(1, 1), cex = 0.72, col = kol_muted)

        if (is.null(res)) {
          text(tab_left, 0.785, "Wspólnych punktów: -", adj = c(0, 1), cex = 0.76, col = kol_tekst)
          text(tab_left, 0.763, "Estymowany czas przejścia: -", adj = c(0, 1), cex = 0.76, col = kol_tekst)
          text(tab_left, 0.741, "Maksymalna korelacja: -", adj = c(0, 1), cex = 0.76, col = kol_tekst)
          text(tab_left, 0.719, "Odległość: -", adj = c(0, 1), cex = 0.76, col = kol_tekst)
          text(tab_left, 0.697, "Średnia prędkość fali: -", adj = c(0, 1), cex = 0.76, col = kol_tekst)
          text(0.50, 0.42, "Brak danych do wygenerowania wykresów dla wybranych kryteriów.",
               adj = c(0.5, 0.5), font = 3, cex = 0.82, col = kol_muted)
          return()
        }

        jednostka_lag <- if (res$krok == "hour") "godz." else "dni"
        jednostka_os  <- if (res$krok == "hour") "godziny" else "dni"
        dyst_txt <- if (is.na(res$dystans_km)) "-" else sprintf("%.1f km", res$dystans_km)
        pred_txt <- if (is.na(res$predkosc_kmh)) {
          "-"
        } else {
          sprintf("%.2f km/h", res$predkosc_kmh)
        }

        # Metryki bezpośrednio pod ramką z parametrami
        text(tab_left, 0.788, sprintf("Wspólnych punktów: %d", nrow(res$wspolne)),
             adj = c(0, 1), cex = 0.76, col = kol_tekst)
        text(tab_left, 0.766, sprintf("Estymowany czas przejścia: %d %s", res$best_lag, jednostka_lag),
             adj = c(0, 1), cex = 0.76, col = kol_tekst)
        text(tab_left, 0.744, sprintf("Maksymalna korelacja: %.3f", res$best_cor),
             adj = c(0, 1), cex = 0.76, col = kol_tekst)
        text(tab_left, 0.722, sprintf("Odległość: %s", dyst_txt),
             adj = c(0, 1), cex = 0.76, col = kol_tekst)
        text(tab_left, 0.700, sprintf("Średnia prędkość fali: %s", pred_txt),
             adj = c(0, 1), cex = 0.76, col = kol_tekst)

        # Wykres 1 (CCF z etykietami wartości) bezpośrednio pod metrykami
        par(fig = c(0.08, 0.92, 0.36, 0.665), new = TRUE, mar = c(4.0, 4.2, 2.6, 1.0), family = "sans")
        ccf_df <- res$ccf_df
        kolory <- ifelse(ccf_df$lag == res$best_lag, "#d73027", "#2b5c8f")
        ylim_ccf <- c(
          min(-1, min(ccf_df$korelacja, na.rm = TRUE) - 0.14),
          max(1, max(ccf_df$korelacja, na.rm = TRUE) + 0.16)
        )

        bp <- barplot(
          height = ccf_df$korelacja,
          col = kolory,
          border = NA,
          ylim = ylim_ccf,
          xlab = paste0("Opóźnienie k [", jednostka_os, "]"),
          ylab = "Współczynnik korelacji r",
          main = "Korelacja krzyżowa",
          cex.main = 0.82,
          cex.lab = 0.75,
          cex.axis = 0.70
        )
        axis(2, cex.axis = 0.70)
        axis(1, at = as.numeric(bp), labels = ccf_df$lag, cex.axis = 0.70)

        etykiety_val <- sprintf("%.2f", ccf_df$korelacja)
        pos_y <- ifelse(
          ccf_df$korelacja >= 0,
          ccf_df$korelacja + 0.05,
          ccf_df$korelacja - 0.12
        )
        adj_y <- ifelse(ccf_df$korelacja >= 0, 0, 1)
        text(
          x = as.numeric(bp),
          y = pos_y,
          labels = etykiety_val,
          adj = c(0.5, adj_y),
          cex = 0.62,
          font = ifelse(ccf_df$lag == res$best_lag, 2, 1),
          col = ifelse(ccf_df$lag == res$best_lag, "#d73027", kol_tekst)
        )

        # Wykres 2 (porównanie przebiegu fali) bezpośrednio pod wykresem 1
        par(
          fig = c(0.08, 0.92, 0.065, 0.335),
          new = TRUE,
          mar = c(4.0, 4.2, 3.4, 1.0),
          xpd = NA,
          family = "sans"
        )
        wsp <- res$wspolne
        shf <- res$df_shift
        x_lim <- range(c(wsp$t, shf$t_przes), na.rm = TRUE)
        y_lim <- range(c(wsp$gorna, wsp$dolna, shf$gorna_przes), na.rm = TRUE)

        plot(
          wsp$t, wsp$gorna,
          type = "l",
          col = "#1f78b4",
          lwd = 1.5,
          xlim = x_lim,
          ylim = y_lim,
          xaxt = "n",
          xlab = "Data pomiaru",
          ylab = "Wartość",
          main = "",
          cex.lab = 0.75,
          cex.axis = 0.70
        )

        # Pełne daty na osi poziomej (z godziną przy kroku godzinnym)
        fmt_os_x <- if (res$krok == "hour") "%Y-%m-%d %H:%M" else "%Y-%m-%d"
        pkt_os_x <- pretty(x_lim, n = 6)
        axis.POSIXct(
          side = 1,
          at = pkt_os_x,
          format = fmt_os_x,
          cex.axis = 0.65,
          las = 1
        )

        lines(wsp$t, wsp$dolna, col = "#d73027", lwd = 1.5)
        lines(shf$t_przes, shf$gorna_przes, col = "#33a02c", lwd = 1.3, lty = 2)

        # Tytuł i legenda nad wykresem poza obszarem rysowania
        usr <- par("usr")
        text(
          x = mean(usr[1:2]),
          y = usr[4] + 0.24 * diff(usr[3:4]),
          labels = "Porównanie przebiegu fali między stacją górną a dolną",
          adj = c(0.5, 0.5),
          font = 2,
          cex = 0.82
        )
        legend(
          x = usr[1],
          y = usr[4] + 0.14 * diff(usr[3:4]),
          legend = c(
            "Stacja górna",
            "Stacja dolna",
            sprintf("Stacja górna (+%d %s)", res$best_lag, jednostka_lag)
          ),
          col = c("#1f78b4", "#d73027", "#33a02c"),
          lty = c(1, 1, 2),
          lwd = c(1.5, 1.5, 1.3),
          horiz = TRUE,
          bty = "n",
          cex = 0.68
        )
      }
    )
  })
}