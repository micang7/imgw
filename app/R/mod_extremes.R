mod_extremes_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Analiza ekstremów i poziomów zwrotu (woda 10-, 50-, 100-letnia)"),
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
            "Przepływ (m³/s)" = "przeplyw"
          ),
          selected = "stan_wody"
        ),
        selectInput(
          ns("metoda"),
          "Model dopasowania:",
          choices = c(
            "Rozkład Gumbela (EV1 - metoda momentów)" = "gumbel",
            "Rozkład log-normalny" = "lognormal",
            "Pozycja wykreślna Weibulla (empiryczny)" = "weibull"
          ),
          selected = "gumbel"
        ),
        numericInput(
          ns("min_obserwacji_rok"),
          "Min. liczba pomiarów w roku hydrologicznym:",
          value = 30,
          min = 1,
          max = 366,
          step = 1
        ),
        div(
          style = "display: flex; gap: 8px; flex-wrap: wrap;",
          actionButton(ns("resetuj"), "Resetuj", class = "btn-secondary"),
          downloadButton(ns("pobierz_pdf"), "Raport PDF", class = "btn-primary")
        ),
        hr(),
        uiOutput(ns("podsumowanie_ekstremow"))
      ),
      mainPanel(
        width = 9,
        uiOutput(ns("komunikat_ekstremow")),
        plotlyOutput(ns("wykres_zwrotu"), height = "520px")
      )
    )
  )
}

mod_extremes_server <- function(id, pool) {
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

    observeEvent(input$resetuj, {
      updateSelectInput(session, "parametr", selected = "stan_wody")
      updateSelectInput(session, "metoda", selected = "gumbel")
      updateNumericInput(session, "min_obserwacji_rok", value = 30)
    })

    maksima_roczne <- reactive({
      req(input$stacja, nzchar(input$stacja), input$parametr)
      blad_modulu(NULL)

      min_n <- max(1L, as.integer(input$min_obserwacji_rok))

      df_raw <- tryCatch(
        dbGetQuery(
          pool,
          "SELECT data_pomiaru, wartosc
           FROM pomiary
           WHERE id_stacji = $1
             AND parametr = $2
           ORDER BY data_pomiaru ASC",
          params = list(input$stacja, input$parametr)
        ),
        error = function(e) {
          blad_modulu(paste("Błąd pobierania danych pomiarowych:", conditionMessage(e)))
          data.frame()
        }
      )

      if (nrow(df_raw) == 0) {
        return(data.frame())
      }

      df_raw %>%
        mutate(
          dt = as.POSIXct(data_pomiaru),
          rok_kal = as.integer(format(dt, "%Y")),
          mies_kal = as.integer(format(dt, "%m")),
          rok_hydro = ifelse(!is.na(mies_kal) & mies_kal >= 11L, rok_kal + 1L, rok_kal),
          wartosc = as.numeric(wartosc)
        ) %>%
        filter(!is.na(rok_hydro), !is.na(wartosc)) %>%
        group_by(rok_hydro) %>%
        summarise(
          liczba_pomiarow = n(),
          maksimum = max(wartosc, na.rm = TRUE),
          data_maksimum = dt[which.max(wartosc)][1],
          .groups = "drop"
        ) %>%
        filter(liczba_pomiarow >= min_n) %>%
        mutate(
          okres_hydro = sprintf(
            "%d (01.11.%d–31.10.%d)",
            rok_hydro,
            rok_hydro - 1L,
            rok_hydro
          )
        ) %>%
        arrange(rok_hydro)
    })

    oblicz_poziomy_zwrotu <- function(x, okresy, metoda) {
      x <- as.numeric(x)
      x <- x[!is.na(x)]
      n <- length(x)
      if (n < 2L) {
        return(rep(NA_real_, length(okresy)))
      }

      if (metoda == "gumbel") {
        s <- stats::sd(x)
        m <- mean(x)
        if (is.na(s) || s == 0) return(rep(m, length(okresy)))
        euler_gamma <- 0.5772156649015329
        scale_param <- s * sqrt(6) / pi
        loc_param <- m - euler_gamma * scale_param
        yt <- -log(-log(1 - 1 / okresy))
        return(loc_param + scale_param * yt)
      }

      if (metoda == "lognormal") {
        if (any(x <= 0)) return(rep(NA_real_, length(okresy)))
        lx <- log(x)
        mu_l <- mean(lx)
        sd_l <- stats::sd(lx)
        if (is.na(sd_l)) return(rep(NA_real_, length(okresy)))
        z <- stats::qnorm(1 - 1 / okresy)
        return(exp(mu_l + sd_l * z))
      }

      # Pozycja wykreślna Weibulla: T = (N + 1) / m
      x_sorted <- sort(x, decreasing = TRUE)
      rangi <- seq_along(x_sorted)
      t_emp <- (n + 1) / rangi
      stats::approx(x = t_emp, y = x_sorted, xout = okresy, rule = 2)$y
    }

    wynik_zwrotu <- reactive({
      df_max <- maksima_roczne()
      okresy <- c(2, 5, 10, 20, 50, 100)

      if (nrow(df_max) < 2L) {
        return(data.frame(
          okres_zwrotu = okresy,
          prawdopodobienstwo_proc = 100 / okresy,
          wartosc = rep(NA_real_, length(okresy)),
          stringsAsFactors = FALSE
        ))
      }

      wartosci <- oblicz_poziomy_zwrotu(df_max$maksimum, okresy, input$metoda)

      data.frame(
        okres_zwrotu = okresy,
        prawdopodobienstwo_proc = round(100 / okresy, 2),
        wartosc = round(wartosci, 2),
        stringsAsFactors = FALSE
      )
    })

    output$komunikat_ekstremow <- renderUI({
      msg <- blad_modulu()
      if (!is.null(msg) && nzchar(msg)) {
        div(class = "alert alert-warning", msg)
      }
    })

    output$podsumowanie_ekstremow <- renderUI({
      df_max <- maksima_roczne()
      df_zwr <- wynik_zwrotu()

      if (nrow(df_max) == 0) {
        return(p("Brak rocznych maksimów spełniających kryteria."))
      }

      q10 <- df_zwr$wartosc[df_zwr$okres_zwrotu == 10]
      q50 <- df_zwr$wartosc[df_zwr$okres_zwrotu == 50]
      q100 <- df_zwr$wartosc[df_zwr$okres_zwrotu == 100]
      idx_max <- which.max(df_max$maksimum)[1]
      max_abs <- df_max$maksimum[idx_max]
      rok_max <- df_max$rok_hydro[idx_max]

      tagList(
        p(strong("Liczba lat hydrologicznych: "), nrow(df_max)),
        p(strong("Absolutne maksimum: "), round(max_abs, 2), sprintf(" (%d)", rok_max)),
        p(strong("Poziom 10-letni: "), ifelse(is.na(q10), "-", q10)),
        p(strong("Poziom 50-letni: "), ifelse(is.na(q50), "-", q50)),
        p(strong("Poziom 100-letni: "), ifelse(is.na(q100), "-", q100))
      )
    })

    output$wykres_zwrotu <- renderPlotly({
      df_max <- maksima_roczne()
      if (nrow(df_max) < 2L) {
        return(
          plot_ly() %>%
            layout(
              title = "Za mało lat hydrologicznych z danymi do wyznaczenia krzywych zwrotu (min. 2 lata)",
              xaxis = list(visible = FALSE),
              yaxis = list(visible = FALSE)
            )
        )
      }

      n <- nrow(df_max)
      ord <- order(df_max$maksimum, decreasing = TRUE)
      x_sorted <- df_max$maksimum[ord]
      lata_sorted <- df_max$okres_hydro[ord]
      rangi <- seq_along(x_sorted)
      t_emp <- (n + 1) / rangi

      t_grid <- exp(seq(log(1.1), log(120), length.out = 100))
      y_grid <- oblicz_poziomy_zwrotu(df_max$maksimum, t_grid, input$metoda)

      plot_ly() %>%
        add_trace(
          x = t_emp,
          y = x_sorted,
          type = "scatter",
          mode = "markers",
          name = "Maksima roczne (Weibull)",
          marker = list(color = "#1f78b4", size = 7),
          text = sprintf(
            "Rok hydr.: %s<br>Okres zwrotu: %.1f lat<br>Maksimum: %.2f",
            lata_sorted,
            t_emp,
            x_sorted
          ),
          hoverinfo = "text"
        ) %>%
        add_trace(
          x = t_grid,
          y = y_grid,
          type = "scatter",
          mode = "lines",
          name = "Krzywa poziomów zwrotu",
          line = list(color = "#d73027", width = 2),
          hovertemplate = "<b>Okres zwrotu:</b> %{x:.1f} lat<br><b>Wartość:</b> %{y:.2f}<extra></extra>"
        ) %>%
        layout(
          title = paste("Krzywa poziomów zwrotu —", input$parametr),
          xaxis = list(title = "Okres zwrotu T [lata] (skala logarytmiczna)", type = "log"),
          yaxis = list(title = "Wartość maksymalna"),
          legend = list(orientation = "h", x = 0, y = -0.2),
          hovermode = "closest"
        )
    })

    output$pobierz_pdf <- downloadHandler(
      filename = function() {
        paste0("raport_ekstremów_", input$stacja, "_", input$parametr, "_", Sys.Date(), ".pdf")
      },
      content = function(file) {
        df_max <- maksima_roczne()
        df_zwr <- wynik_zwrotu()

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
          "przeplyw" = "Przepływ (m³/s)"
        )
        nazwa_param <- if (input$parametr %in% names(etykiety_param)) {
          etykiety_param[[input$parametr]]
        } else {
          input$parametr
        }

        etykiety_metod <- c(
          "gumbel" = "Gumbel (EV1)",
          "lognormal" = "Log-normalny",
          "weibull" = "Weibull (empiryczny)"
        )
        nazwa_metody <- if (input$metoda %in% names(etykiety_metod)) {
          etykiety_metod[[input$metoda]]
        } else {
          input$metoda
        }

        kol_granat <- "#1B365D"
        kol_tekst <- "#22252A"
        kol_muted <- "#5A626A"
        kol_linia <- "#C8D0D8"
        kol_tlo_zebra <- "#F6F8FA"
        kol_karta <- "#FAFBFD"

        max_tbl <- if (nrow(df_max) > 0) {
          df_max %>%
            arrange(desc(rok_hydro)) %>%
            mutate(
              maksimum = round(maksimum, 2),
              data_maksimum = format(as.POSIXct(data_maksimum), "%Y-%m-%d %H:%M")
            ) %>%
            select(okres_hydro, liczba_pomiarow, data_maksimum, maksimum)
        } else {
          data.frame(
            okres_hydro = character(),
            liczba_pomiarow = integer(),
            data_maksimum = character(),
            maksimum = numeric(),
            stringsAsFactors = FALSE
          )
        }

        wys_wiersza <- 0.0195
        wiersze_strona_1 <- 28L
        wiersze_kolejne <- 38L

        liczba_stron <- if (nrow(max_tbl) <= wiersze_strona_1) {
          1L
        } else {
          1L + ceiling((nrow(max_tbl) - wiersze_strona_1) / wiersze_kolejne)
        }

        grDevices::pdf(file, width = 8.27, height = 11.69, encoding = "ISOLatin2")
        on.exit(grDevices::dev.off(), add = TRUE)

        tab_left <- 0.08
        tab_right <- 0.92

        rysuj_strone <- function(nr_strony) {
          par(mar = c(0.5, 0.5, 0.5, 0.5), family = "sans")
          plot.new()
          plot.window(xlim = c(0, 1), ylim = c(0, 1))

          text(tab_left, 0.955, "Raport ekstremów i poziomów zwrotu IMGW",
               adj = c(0, 1), font = 2, cex = 1.25, col = kol_granat)

          rect(tab_left, 0.855, tab_right, 0.918, col = kol_karta, border = kol_linia, lwd = 0.9)

          text(tab_left + 0.015, 0.902, "Stacja:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
          text(tab_left + 0.085, 0.902, opis_stacji, adj = c(0, 1), font = 2, cex = 0.76, col = kol_tekst)

          text(0.52, 0.902, "Parametr:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
          text(0.61, 0.902, nazwa_param, adj = c(0, 1), font = 1, cex = 0.78, col = kol_tekst)

          text(tab_left + 0.015, 0.875, "Model:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
          text(tab_left + 0.085, 0.875, nazwa_metody, adj = c(0, 1), cex = 0.76, col = kol_tekst)

          text(0.52, 0.875, "Min. pom./rok:", adj = c(0, 1), font = 2, cex = 0.78, col = kol_muted)
          text(0.64, 0.875, as.character(as.integer(input$min_obserwacji_rok)),
               adj = c(0, 1), cex = 0.76, col = kol_tekst)

          text(tab_left, 0.032, sprintf("Wygenerowano: %s", format(Sys.time(), "%Y-%m-%d %H:%M", tz = "Europe/Warsaw")),
               adj = c(0, 1), cex = 0.72, col = kol_muted)
          text(tab_right, 0.032, sprintf("Strona %d z %d", nr_strony, liczba_stron),
               adj = c(1, 1), cex = 0.72, col = kol_muted)

          if (nr_strony == 1L) {
            # Tabela 1: Szacowane poziomy zwrotu (tylko na pierwszej stronie)
            text(tab_left, 0.834, "Szacowane poziomy zwrotu",
                 adj = c(0, 1), font = 2, cex = 0.84, col = kol_granat)

            z_top <- 0.808
            z_bot <- 0.780
            rect(tab_left, z_bot, tab_right, z_top, col = kol_granat, border = kol_granat)
            text(0.10, 0.794, "Okres zwrotu [lata]", adj = c(0, 0.5), font = 2, cex = 0.71, col = "white")
            text(0.55, 0.794, "Prawdopodobieństwo przekroczenia [%]", adj = c(0.5, 0.5), font = 2, cex = 0.71, col = "white")
            text(0.90, 0.794, "Szacowana wartość", adj = c(1, 0.5), font = 2, cex = 0.71, col = "white")

            for (k in seq_len(nrow(df_zwr))) {
              y_t <- z_bot - (k - 1L) * wys_wiersza
              y_b <- y_t - wys_wiersza
              y_m <- (y_t + y_b) / 2
              if (k %% 2L == 0L) {
                rect(tab_left, y_b, tab_right, y_t, col = kol_tlo_zebra, border = NA)
              }
              wart_str <- if (is.na(df_zwr$wartosc[k])) "-" else sprintf("%.2f", df_zwr$wartosc[k])
              text(0.10, y_m, as.character(df_zwr$okres_zwrotu[k]), adj = c(0, 0.5), cex = 0.71, col = kol_tekst)
              text(0.55, y_m, sprintf("%.2f", df_zwr$prawdopodobienstwo_proc[k]), adj = c(0.5, 0.5), cex = 0.71, col = kol_tekst)
              text(0.90, y_m, wart_str, adj = c(1, 0.5), cex = 0.71, col = kol_tekst)
            }
            z_end <- z_bot - nrow(df_zwr) * wys_wiersza
            segments(tab_left, z_end, tab_right, z_end, col = kol_granat, lwd = 1.0)

            # Tabela 2: Maksima roczne w układzie lat hydrologicznych
            m_title_y <- z_end - 0.022
            text(tab_left, m_title_y, "Maksima roczne w układzie lat hydrologicznych",
                 adj = c(0, 1), font = 2, cex = 0.84, col = kol_granat)

            m_top <- m_title_y - 0.024
            m_bot <- m_top - 0.028
            m_mid_hdr <- (m_top + m_bot) / 2
            rect(tab_left, m_bot, tab_right, m_top, col = kol_granat, border = kol_granat)
            text(0.095, m_mid_hdr, "Rok hydrologiczny", adj = c(0, 0.5), font = 2, cex = 0.71, col = "white")
            text(0.49,  m_mid_hdr, "Liczba pomiarów",   adj = c(0.5, 0.5), font = 2, cex = 0.71, col = "white")
            text(0.60,  m_mid_hdr, "Data maksimum",     adj = c(0, 0.5), font = 2, cex = 0.71, col = "white")
            text(0.905, m_mid_hdr, "Maksimum",          adj = c(1, 0.5), font = 2, cex = 0.71, col = "white")

            return(m_bot)
          } else {
            # Kolejne strony: wyłącznie kontynuacja tabeli Maksima roczne
            text(tab_left, 0.834, "Maksima roczne w układzie lat hydrologicznych",
                 adj = c(0, 1), font = 2, cex = 0.84, col = kol_granat)

            m_top <- 0.808
            m_bot <- 0.780
            m_mid_hdr <- (m_top + m_bot) / 2
            rect(tab_left, m_bot, tab_right, m_top, col = kol_granat, border = kol_granat)
            text(0.095, m_mid_hdr, "Rok hydrologiczny", adj = c(0, 0.5), font = 2, cex = 0.71, col = "white")
            text(0.49,  m_mid_hdr, "Liczba pomiarów",   adj = c(0.5, 0.5), font = 2, cex = 0.71, col = "white")
            text(0.60,  m_mid_hdr, "Data maksimum",     adj = c(0, 0.5), font = 2, cex = 0.71, col = "white")
            text(0.905, m_mid_hdr, "Maksimum",          adj = c(1, 0.5), font = 2, cex = 0.71, col = "white")

            return(m_bot)
          }
        }

        if (nrow(max_tbl) == 0) {
          m_top_rows <- rysuj_strone(1L)
          rect(tab_left, m_top_rows - 0.05, tab_right, m_top_rows, col = kol_karta, border = kol_linia, lwd = 0.8)
          text(0.50, m_top_rows - 0.025, "Brak rocznych maksimów spełniających kryteria.",
               adj = c(0.5, 0.5), font = 3, cex = 0.71, col = kol_muted)
          return()
        }

        for (s in seq_len(liczba_stron)) {
          m_top_rows <- rysuj_strone(s)
          if (s == 1L) {
            i_start <- 1L
            i_end <- min(wiersze_strona_1, nrow(max_tbl))
          } else {
            i_start <- wiersze_strona_1 + (s - 2L) * wiersze_kolejne + 1L
            i_end <- min(i_start + wiersze_kolejne - 1L, nrow(max_tbl))
          }

          idx_w <- 0L
          for (i in i_start:i_end) {
            idx_w <- idx_w + 1L
            row <- max_tbl[i, ]
            y_t <- m_top_rows - (idx_w - 1L) * wys_wiersza
            y_b <- y_t - wys_wiersza
            y_m <- (y_t + y_b) / 2

            if (idx_w %% 2L == 0L) {
              rect(tab_left, y_b, tab_right, y_t, col = kol_tlo_zebra, border = NA)
            }

            text(0.095, y_m, as.character(row$okres_hydro), adj = c(0, 0.5), cex = 0.71, col = kol_tekst)
            text(0.49,  y_m, as.character(row$liczba_pomiarow), adj = c(0.5, 0.5), cex = 0.71, col = kol_tekst)
            text(0.60,  y_m, as.character(row$data_maksimum), adj = c(0, 0.5), cex = 0.71, col = kol_tekst)
            text(0.905, y_m, sprintf("%.2f", as.numeric(row$maksimum)), adj = c(1, 0.5), cex = 0.71, col = kol_tekst)
          }

          m_end <- m_top_rows - idx_w * wys_wiersza
          segments(tab_left, m_end, tab_right, m_end, col = kol_granat, lwd = 1.0)
        }
      }
    )
  })
}