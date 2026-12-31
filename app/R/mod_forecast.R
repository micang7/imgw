wyodrebnij_nazwe_rzeki_prognoza <- function(x) {
  x_chr <- as.character(x)
  ifelse(
    is.na(x_chr) | !nzchar(trimws(x_chr)),
    NA_character_,
    trimws(sub("\\s*\\([0-9]+\\)\\s*$", "", trimws(x_chr)))
  )
}

mod_forecast_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Krótkoterminowa prognoza stanu wód i parametrów"),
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
            "Przepływ (m³/s)" = "przeplyw",
            "Temperatura wody (°C)" = "temperatura_wody"
          ),
          selected = "stan_wody"
        ),
        selectInput(
          ns("metoda"),
          "Model prognozowania:",
          choices = c(
            "Wygładzanie Holta (z tłumieniem trendu)" = "holt_damped",
            "Model autoregresyjny AR" = "ar_model",
            "Regresja ze stacją górną (opóźnienie)" = "upstream_lag"
          ),
          selected = "holt_damped"
        ),
        sliderInput(
          ns("dni_historii"),
          "Okno danych historycznych (dni wstecz):",
          min = 14,
          max = 365,
          value = 90,
          step = 7
        ),
        sliderInput(
          ns("horyzont"),
          "Horyzont prognozy (liczba kroków):",
          min = 1,
          max = 24,
          value = 7,
          step = 1
        ),
        div(
          style = "display: flex; gap: 8px; flex-wrap: wrap;",
          actionButton(ns("resetuj"), "Resetuj", class = "btn-secondary"),
          downloadButton(ns("pobierz_pdf"), "Raport PDF", class = "btn-primary")
        ),
        hr(),
        uiOutput(ns("podsumowanie_prognozy"))
      ),
      mainPanel(
        width = 9,
        uiOutput(ns("komunikat_prognozy")),
        plotlyOutput(ns("wykres_prognozy"), height = "520px")
      )
    )
  )
}

mod_forecast_server <- function(id, pool) {
  moduleServer(id, function(input, output, session) {
    blad_modulu <- reactiveVal(NULL)

    lista_stacji <- reactive({
      tryCatch(
        dbGetQuery(
          pool,
          "SELECT id_stacji, stacja, rzeka, kilometr_biegu_rzeki, stan_ostrzegawczy, stan_alarmowy
           FROM stacje
           ORDER BY stacja, id_stacji"
        ) %>%
          mutate(
            rzeka_nazwa = wyodrebnij_nazwe_rzeki_prognoza(rzeka),
            kilometr_biegu_rzeki = as.numeric(kilometr_biegu_rzeki),
            stan_ostrzegawczy = as.numeric(stan_ostrzegawczy),
            stan_alarmowy = as.numeric(stan_alarmowy)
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
        ifelse(is.na(df$rzeka_nazwa) | !nzchar(df$rzeka_nazwa), "-", df$rzeka_nazwa),
        " [", df$id_stacji, "]"
      )

      wybory <- setNames(df$id_stacji, etykiety)
      obecny <- isolate(input$stacja)
      wybrany <- if (!is.null(obecny) && obecny %in% df$id_stacji) obecny else df$id_stacji[1]

      updateSelectInput(session, "stacja", choices = wybory, selected = wybrany)
    })

    observeEvent(input$resetuj, {
      updateSelectInput(session, "parametr", selected = "stan_wody")
      updateSelectInput(session, "metoda", selected = "holt_damped")
      updateSliderInput(session, "dni_historii", value = 90)
      updateSliderInput(session, "horyzont", value = 7)
    })

    prognozuj_holt_damped <- function(y, h, alpha = 0.35, beta = 0.15, phi = 0.85) {
      n <- length(y)
      l <- y[1]
      b <- if (n >= 2L) y[2] - y[1] else 0
      fitted_vals <- numeric(n)
      fitted_vals[1] <- l

      for (t in 2:n) {
        pred_1 <- l + phi * b
        fitted_vals[t] <- pred_1
        l_new <- alpha * y[t] + (1 - alpha) * pred_1
        b <- beta * (l_new - l) + (1 - beta) * phi * b
        l <- l_new
      }

      residu <- y - fitted_vals
      sigma <- stats::sd(residu, na.rm = TRUE)
      if (is.na(sigma)) sigma <- 0

      fc <- numeric(h)
      se <- numeric(h)
      phi_sum <- 0
      for (k in seq_len(h)) {
        phi_sum <- phi_sum + phi^k
        fc[k] <- l + phi_sum * b
        se[k] <- sigma * sqrt(1 + 0.15 * (k - 1))
      }

      list(fc = fc, se = se, model_info = "Wygładzanie Holta (tłumiony trend)")
    }

    prognozuj_ar <- function(y, h) {
      n <- length(y)
      fit <- tryCatch(
        stats::ar(y, aic = TRUE, order.max = min(7L, max(1L, floor(n / 4)))),
        error = function(e) NULL
      )

      if (is.null(fit)) {
        return(prognozuj_holt_damped(y, h))
      }

      pr <- stats::predict(fit, n.ahead = h)
      sigma <- sqrt(max(0, fit$var.pred))
      se <- as.numeric(pr$se)
      if (all(is.na(se)) || length(se) != h) {
        se <- rep(sigma, h)
      }

      list(
        fc = as.numeric(pr$pred),
        se = se,
        model_info = sprintf("Model AR(%d)", max(1L, fit$order))
      )
    }

    prognozuj_z_gorna_stacja <- function(df_doc, df_gor, h) {
      y_doc <- df_doc$wartosc

      if (is.null(df_gor) || nrow(df_gor) < 10L) {
        fallback <- prognozuj_ar(y_doc, h)
        fallback$model_info <- paste0(fallback$model_info, " [brak danych stacji górnej]")
        return(fallback)
      }

      df_join <- dplyr::inner_join(
        df_doc %>% dplyr::select(t, y_doc = wartosc),
        df_gor %>% dplyr::select(t, y_gor = wartosc),
        by = "t"
      ) %>%
        dplyr::arrange(t)

      if (nrow(df_join) < 10L) {
        fallback <- prognozuj_ar(y_doc, h)
        fallback$model_info <- paste0(fallback$model_info, " [mało wspólnych punktów]")
        return(fallback)
      }

      best_lag <- 1L
      best_r2 <- -Inf
      best_mod <- NULL

      for (lag_k in 1:min(5L, nrow(df_join) - 6L)) {
        m_idx <- (lag_k + 1L):nrow(df_join)
        target <- df_join$y_doc[m_idx]
        lag_gor <- df_join$y_gor[m_idx - lag_k]
        lag_doc <- df_join$y_doc[m_idx - 1L]
        fit_lm <- stats::lm(target ~ lag_doc + lag_gor)
        r2 <- summary(fit_lm)$r.squared
        if (!is.na(r2) && r2 > best_r2) {
          best_r2 <- r2
          best_lag <- lag_k
          best_mod <- fit_lm
        }
      }

      if (is.null(best_mod)) {
        return(prognozuj_ar(y_doc, h))
      }

      coefs <- stats::coef(best_mod)
      b0 <- ifelse(is.na(coefs[1]), 0, coefs[1])
      b1 <- ifelse(is.na(coefs[2]), 0, coefs[2])
      b2 <- ifelse(is.na(coefs[3]), 0, coefs[3])

      last_gor_vals <- tail(df_gor$wartosc, best_lag)
      last_gor_val <- tail(df_gor$wartosc, 1L)

      fc <- numeric(h)
      curr_doc <- tail(y_doc, 1L)
      sigma <- stats::sd(stats::residuals(best_mod), na.rm = TRUE)
      if (is.na(sigma)) sigma <- 0

      for (k in seq_len(h)) {
        g_val <- if (k <= length(last_gor_vals)) last_gor_vals[k] else last_gor_val
        curr_doc <- b0 + b1 * curr_doc + b2 * g_val
        fc[k] <- curr_doc
      }

      se <- sigma * sqrt(seq_len(h))
      list(
        fc = fc,
        se = se,
        model_info = sprintf("Regresja ze stacją górną (opóźnienie = %d)", best_lag)
      )
    }

    pobierz_okno_stacji <- function(id_st, param, okno_dni) {
      data_od <- format(Sys.Date() - okno_dni, "%Y-%m-%d 00:00:00")

      df_recent <- tryCatch(
        dbGetQuery(
          pool,
          "SELECT data_pomiaru, wartosc
           FROM pomiary
           WHERE id_stacji = $1
             AND parametr = $2
             AND data_pomiaru >= $3::timestamp
           ORDER BY data_pomiaru ASC",
          params = list(id_st, param, data_od)
        ),
        error = function(e) {
          blad_modulu(paste("Błąd pobierania danych pomiarowych:", conditionMessage(e)))
          data.frame()
        }
      )

      if (nrow(df_recent) >= 6L) {
        return(list(df = df_recent, fallback = FALSE, data_od_eff = data_od))
      }

      # Gdy brak wystarczającej liczby świeżych pomiarów, pobierz ostatni dostępny okres z bazy
      ostatni_dt <- tryCatch(
        dbGetQuery(
          pool,
          "SELECT MAX(data_pomiaru) AS max_dt
           FROM pomiary
           WHERE id_stacji = $1
             AND parametr = $2",
          params = list(id_st, param)
        )$max_dt[1],
        error = function(e) NA
      )

      if (is.na(ostatni_dt)) {
        return(list(df = data.frame(), fallback = TRUE, data_od_eff = NA_character_))
      }

      max_posix <- as.POSIXct(ostatni_dt, tz = "Europe/Warsaw")
      od_posix <- max_posix - okno_dni * 86400
      od_str <- format(od_posix, "%Y-%m-%d %H:%M:%S")
      do_str <- format(max_posix, "%Y-%m-%d %H:%M:%S")

      df_hist_tail <- tryCatch(
        dbGetQuery(
          pool,
          "SELECT data_pomiaru, wartosc
           FROM pomiary
           WHERE id_stacji = $1
             AND parametr = $2
             AND data_pomiaru >= $3::timestamp
             AND data_pomiaru <= $4::timestamp
           ORDER BY data_pomiaru ASC",
          params = list(id_st, param, od_str, do_str)
        ),
        error = function(e) data.frame()
      )

      list(df = df_hist_tail, fallback = TRUE, data_od_eff = od_str)
    }

    wynik_prognozy <- reactive({
      req(input$stacja, nzchar(input$stacja), input$parametr, input$metoda)
      blad_modulu(NULL)

      okno_dni <- as.integer(input$dni_historii)
      h <- as.integer(input$horyzont)

      pobrane <- pobierz_okno_stacji(input$stacja, input$parametr, okno_dni)
      df_raw <- pobrane$df

      if (nrow(df_raw) < 6L) {
        blad_modulu("Za mało danych historycznych dla wybranej stacji i parametru (wymagane min. 6 odczytów).")
        return(NULL)
      }

      df_hist <- df_raw %>%
        mutate(
          t = as.POSIXct(data_pomiaru, tz = "Europe/Warsaw"),
          wartosc = as.numeric(wartosc)
        ) %>%
        filter(!is.na(t), !is.na(wartosc)) %>%
        arrange(t)

      if (nrow(df_hist) < 6L) {
        blad_modulu("Za mało poprawnych odczytów po oczyszczeniu braków danych (wymagane min. 6).")
        return(NULL)
      }

      dt_diffs <- as.numeric(difftime(tail(df_hist$t, 20L), head(tail(df_hist$t, 21L), -1L), units = "secs"))
      dt_diffs <- dt_diffs[!is.na(dt_diffs) & dt_diffs > 0]
      krok_sek <- if (length(dt_diffs) > 0) stats::median(dt_diffs) else 86400

      y <- df_hist$wartosc

      if (input$metoda == "holt_damped") {
        m_res <- prognozuj_holt_damped(y, h)
      } else if (input$metoda == "ar_model") {
        m_res <- prognozuj_ar(y, h)
      } else {
        st_meta <- lista_stacji()
        st_cur <- st_meta[st_meta$id_stacji == input$stacja, , drop = FALSE]
        gorna_id <- NA_character_

        if (nrow(st_cur) > 0 && !is.na(st_cur$rzeka_nazwa[1]) && !is.na(st_cur$kilometr_biegu_rzeki[1])) {
          kandydaci <- st_meta %>%
            filter(
              id_stacji != input$stacja,
              rzeka_nazwa == st_cur$rzeka_nazwa[1],
              !is.na(kilometr_biegu_rzeki),
              kilometr_biegu_rzeki > st_cur$kilometr_biegu_rzeki[1]
            ) %>%
            arrange(kilometr_biegu_rzeki)
          if (nrow(kandydaci) > 0) {
            gorna_id <- kandydaci$id_stacji[1]
          }
        }

        df_gor <- if (!is.na(gorna_id)) {
          pobierz_okno_stacji(gorna_id, input$parametr, okno_dni)$df %>%
            mutate(
              t = as.POSIXct(data_pomiaru, tz = "Europe/Warsaw"),
              wartosc = as.numeric(wartosc)
            ) %>%
            filter(!is.na(t), !is.na(wartosc)) %>%
            arrange(t)
        } else {
          data.frame()
        }

        m_res <- prognozuj_z_gorna_stacja(df_hist, df_gor, h)
      }

      t_last <- tail(df_hist$t, 1L)
      t_fc <- t_last + seq_len(h) * krok_sek
      z_crit <- 1.96

      df_fc <- data.frame(
        t = t_fc,
        prognoza = round(m_res$fc, 2),
        dolny = round(m_res$fc - z_crit * m_res$se, 2),
        gorny = round(m_res$fc + z_crit * m_res$se, 2),
        stringsAsFactors = FALSE
      )

      st_meta <- lista_stacji()
      st_row <- st_meta[st_meta$id_stacji == input$stacja, , drop = FALSE]
      stan_ostrz <- if (nrow(st_row) > 0 && input$parametr == "stan_wody") st_row$stan_ostrzegawczy[1] else NA_real_
      stan_alarm <- if (nrow(st_row) > 0 && input$parametr == "stan_wody") st_row$stan_alarmowy[1] else NA_real_

      list(
        df_hist = df_hist,
        df_fc = df_fc,
        model_info = m_res$model_info,
        krok_sek = krok_sek,
        fallback = isTRUE(pobrane$fallback),
        stan_ostrzegawczy = stan_ostrz,
        stan_alarmowy = stan_alarm
      )
    })

    output$komunikat_prognozy <- renderUI({
      msg <- blad_modulu()
      if (!is.null(msg) && nzchar(msg)) {
        return(div(class = "alert alert-warning", msg))
      }
      res <- wynik_prognozy()
      if (!is.null(res) && isTRUE(res$fallback)) {
        div(
          class = "alert alert-info",
          "Brak co najmniej 6 pomiarów od bieżącej daty w wybranym oknie — użyto ostatniego dostępnego okresu w bazie dla tej stacji i parametru."
        )
      }
    })

    output$podsumowanie_prognozy <- renderUI({
      res <- wynik_prognozy()
      if (is.null(res)) {
        return(p("Brak danych do wygenerowania prognozy."))
      }

      ostatnia_obs <- tail(res$df_hist$wartosc, 1L)
      prog_koniec <- tail(res$df_fc$prognoza, 1L)
      prog_max <- max(res$df_fc$prognoza, na.rm = TRUE)

      tagList(
        p(strong("Model: "), res$model_info),
        p(strong("Liczba punktów uczących: "), nrow(res$df_hist)),
        p(strong("Ostatni pomiar: "), round(ostatnia_obs, 2)),
        p(strong("Prognoza (horyzont): "), prog_koniec),
        p(strong("Maks. w prognozie: "), prog_max)
      )
    })

    output$wykres_prognozy <- renderPlotly({
      res <- wynik_prognozy()
      if (is.null(res)) {
        return(
          plot_ly() %>%
            layout(
              title = "Brak danych do wyświetlenia prognozy",
              xaxis = list(visible = FALSE),
              yaxis = list(visible = FALSE)
            )
        )
      }

      p <- plot_ly() %>%
        add_trace(
          data = res$df_hist,
          x = ~t,
          y = ~wartosc,
          type = "scatter",
          mode = "lines",
          name = "Obserwacje historyczne",
          line = list(color = "#1f78b4", width = 1.6),
          hovertemplate = "<b>Obserwacja</b><br>%{x|%Y-%m-%d %H:%M}<br>Wartość: %{y:.2f}<extra></extra>"
        ) %>%
        add_trace(
          data = res$df_fc,
          x = ~t,
          y = ~gorny,
          type = "scatter",
          mode = "lines",
          name = "Górna granica (95%)",
          line = list(color = "rgba(215, 48, 39, 0.25)", width = 1, dash = "dot"),
          showlegend = FALSE,
          hoverinfo = "skip"
        ) %>%
        add_trace(
          data = res$df_fc,
          x = ~t,
          y = ~dolny,
          type = "scatter",
          mode = "lines",
          name = "Przedział ufności 95%",
          fill = "tonexty",
          fillcolor = "rgba(215, 48, 39, 0.14)",
          line = list(color = "rgba(215, 48, 39, 0.25)", width = 1, dash = "dot"),
          hovertemplate = "<b>Dolna granica (95%)</b><br>%{x|%Y-%m-%d %H:%M}<br>Wartość: %{y:.2f}<extra></extra>"
        ) %>%
        add_trace(
          data = res$df_fc,
          x = ~t,
          y = ~prognoza,
          type = "scatter",
          mode = "lines+markers",
          name = "Prognoza",
          line = list(color = "#d73027", width = 2),
          marker = list(color = "#d73027", size = 5),
          hovertemplate = "<b>Prognoza</b><br>%{x|%Y-%m-%d %H:%M}<br>Wartość: %{y:.2f}<extra></extra>"
        )

      x_all <- range(c(res$df_hist$t, res$df_fc$t), na.rm = TRUE)

      if (input$parametr == "stan_wody" && !is.na(res$stan_ostrzegawczy)) {
        p <- p %>%
          add_trace(
            x = x_all,
            y = rep(res$stan_ostrzegawczy, 2),
            type = "scatter",
            mode = "lines",
            name = paste0("Stan ostrzegawczy (", res$stan_ostrzegawczy, " cm)"),
            line = list(color = "#fc8d59", width = 1.4, dash = "dash"),
            hoverinfo = "name"
          )
      }

      if (input$parametr == "stan_wody" && !is.na(res$stan_alarmowy)) {
        p <- p %>%
          add_trace(
            x = x_all,
            y = rep(res$stan_alarmowy, 2),
            type = "scatter",
            mode = "lines",
            name = paste0("Stan alarmowy (", res$stan_alarmowy, " cm)"),
            line = list(color = "#9e2a2b", width = 1.4, dash = "dash"),
            hoverinfo = "name"
          )
      }

      p %>%
        layout(
          title = paste("Prognoza szeregu czasowego —", input$parametr),
          xaxis = list(title = "Data i czas"),
          yaxis = list(title = "Wartość"),
          legend = list(orientation = "h", x = 0, y = -0.2),
          hovermode = "closest"
        )
    })

    output$pobierz_pdf <- downloadHandler(
      filename = function() {
        paste0("raport_prognozy_", input$stacja, "_", input$parametr, "_", Sys.Date(), ".pdf")
      },
      content = function(file) {
        res <- wynik_prognozy()
        st_meta <- lista_stacji()
        st_row <- if (nrow(st_meta) > 0) st_meta[st_meta$id_stacji == input$stacja, , drop = FALSE] else data.frame()

        nazwa_st <- if (nrow(st_row) > 0 && !is.na(st_row$stacja[1]) && nzchar(st_row$stacja[1])) {
          st_row$stacja[1]
        } else {
          input$stacja
        }
        nazwa_rz <- if (nrow(st_row) > 0 && !is.na(st_row$rzeka_nazwa[1]) && nzchar(st_row$rzeka_nazwa[1])) {
          st_row$rzeka_nazwa[1]
        } else {
          "-"
        }
        opis_stacji <- paste0(nazwa_st, ", ", nazwa_rz, " [", input$stacja, "]")

        kol_granat <- "#1B365D"
        kol_tekst <- "#22252A"
        kol_muted <- "#5A626A"
        kol_linia <- "#C8D0D8"
        kol_tlo_zebra <- "#F6F8FA"
        kol_karta <- "#FAFBFD"

        grDevices::pdf(file, width = 8.27, height = 11.69, encoding = "ISOLatin2")
        on.exit(grDevices::dev.off(), add = TRUE)

        par(mar = c(0.5, 0.5, 0.5, 0.5), family = "sans")
        plot.new()
        plot.window(xlim = c(0, 1), ylim = c(0, 1))

        tab_left <- 0.08
        tab_right <- 0.92

        text(tab_left, 0.955, "Raport prognozy hydrologicznej IMGW",
             adj = c(0, 1), font = 2, cex = 1.25, col = kol_granat)

        rect(tab_left, 0.855, tab_right, 0.918, col = kol_karta, border = kol_linia, lwd = 0.9)
        text(tab_left + 0.015, 0.902, "Stacja:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
        text(tab_left + 0.085, 0.902, opis_stacji, adj = c(0, 1), font = 2, cex = 0.76, col = kol_tekst)

        text(0.52, 0.902, "Parametr:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
        text(0.61, 0.902, as.character(input$parametr), adj = c(0, 1), cex = 0.76, col = kol_tekst)

        text(tab_left + 0.015, 0.875, "Model:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
        text(tab_left + 0.085, 0.875, if (!is.null(res)) res$model_info else input$metoda, adj = c(0, 1), cex = 0.74, col = kol_tekst)

        text(0.52, 0.875, "Okno / Horyzont:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
        text(0.66, 0.875, sprintf("%d dni / %d kroków", as.integer(input$dni_historii), as.integer(input$horyzont)),
             adj = c(0, 1), cex = 0.74, col = kol_tekst)

        text(tab_left, 0.032, sprintf("Wygenerowano: %s", format(Sys.time(), "%Y-%m-%d %H:%M", tz = "Europe/Warsaw")),
             adj = c(0, 1), cex = 0.72, col = kol_muted)
        text(tab_right, 0.032, "Strona 1 z 1", adj = c(1, 1), cex = 0.72, col = kol_muted)

        if (is.null(res) || nrow(res$df_fc) == 0) {
          text(0.50, 0.70, "Brak danych do wygenerowania tabeli prognozy.",
               adj = c(0.5, 0.5), font = 3, cex = 0.82, col = kol_muted)
          return()
        }

        y_hdr_top <- 0.810
        y_hdr_bot <- 0.782
        rect(tab_left, y_hdr_bot, tab_right, y_hdr_top, col = kol_granat, border = kol_granat)
        text(0.10, 0.796, "Termin prognozy", adj = c(0, 0.5), font = 2, cex = 0.71, col = "white")
        text(0.46, 0.796, "Dolna (95%)",    adj = c(1, 0.5), font = 2, cex = 0.71, col = "white")
        text(0.68, 0.796, "Prognoza",        adj = c(1, 0.5), font = 2, cex = 0.71, col = "white")
        text(0.90, 0.796, "Górna (95%)",     adj = c(1, 0.5), font = 2, cex = 0.71, col = "white")

        fc_tbl <- res$df_fc
        wys_wiersza <- 0.0195
        n_rows <- min(nrow(fc_tbl), 36L)

        for (i in seq_len(n_rows)) {
          row <- fc_tbl[i, ]
          y_t <- y_hdr_bot - (i - 1L) * wys_wiersza
          y_b <- y_t - wys_wiersza
          y_m <- (y_t + y_b) / 2

          if (i %% 2L == 0L) {
            rect(tab_left, y_b, tab_right, y_t, col = kol_tlo_zebra, border = NA)
          }

          text(0.10, y_m, format(row$t, "%Y-%m-%d %H:%M"), adj = c(0, 0.5), cex = 0.71, col = kol_tekst)
          text(0.46, y_m, sprintf("%.2f", row$dolny), adj = c(1, 0.5), cex = 0.71, col = kol_tekst)
          text(0.68, y_m, sprintf("%.2f", row$prognoza), adj = c(1, 0.5), font = 2, cex = 0.71, col = kol_tekst)
          text(0.90, y_m, sprintf("%.2f", row$gorny), adj = c(1, 0.5), cex = 0.71, col = kol_tekst)
        }

        y_end <- y_hdr_bot - n_rows * wys_wiersza
        segments(tab_left, y_end, tab_right, y_end, col = kol_granat, lwd = 1.0)
      }
    )
  })
}