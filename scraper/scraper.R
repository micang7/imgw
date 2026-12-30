library(jsonlite)
library(tidyverse)
library(DBI)
library(RPostgres)
library(logger)

interval <- as.integer(Sys.getenv("SCRAPE_INTERVAL_SEC"))

format_chr <- function(x) {
  ifelse(is.na(x), "NULL", paste0("'", gsub("'", "''", x), "'"))
}

format_num <- function(x) {
  ifelse(is.na(x), "NULL", x)
}

get_con <- function() {
  dbConnect(
    RPostgres::Postgres(),
    host     = Sys.getenv("DB_HOST"),
    port     = as.integer(Sys.getenv("DB_PORT")),
    dbname   = Sys.getenv("DB_NAME"),
    user     = Sys.getenv("DB_USER"),
    password = Sys.getenv("DB_PSWD"),
    sslmode  = "require"
  )
}

run_cycle <- function() {
  log_info("IMGW API hydro data scraping...")
  dane <- fromJSON("https://danepubliczne.imgw.pl/api/data/hydro/")

  dane <- dane %>% transmute(
    id_stacji                     = as.character(id_stacji),
    stacja                        = as.character(stacja),
    rzeka                         = as.character(rzeka),
    wojewodztwo                   = as.character(wojewodztwo),
    lon                           = as.numeric(lon),
    lat                           = as.numeric(lat),
    rok_zalozenia_stacji          = as.integer(rok_zalozenia_stacji),
    rzedna_zerawodowskazu         = as.numeric(rzedna_zerawodowskazu),
    kilometr_biegu_rzeki          = as.numeric(kilometr_biegu_rzeki),
    stan_alarmowy                 = as.integer(stan_alarmowy),
    stan_ostrzegawczy             = as.integer(stan_ostrzegawczy),
    stan_wody                     = as.double(stan_wody),
    stan_wody_data_pomiaru        = ymd_hms(stan_wody_data_pomiaru, tz = "Europe/Warsaw"),
    temperatura_wody              = as.double(temperatura_wody),
    temperatura_wody_data_pomiaru = ymd_hms(temperatura_wody_data_pomiaru, tz = "Europe/Warsaw"),
    przeplyw                      = as.double(przeplyw),
    przeplyw_data                 = ymd_hms(przeplyw_data, tz = "Europe/Warsaw")
  )

  dane_stan_wody <- dane %>% mutate(
    parametr = "stan_wody",
    wartosc = stan_wody,
    data_pomiaru = stan_wody_data_pomiaru
  )
  dane_temperatura_wody <- dane %>% mutate(
    parametr = "temperatura_wody",
    wartosc = temperatura_wody,
    data_pomiaru = temperatura_wody_data_pomiaru
  )
  dane_przeplyw <- dane %>% mutate(
    parametr = "przeplyw",
    wartosc = przeplyw,
    data_pomiaru = przeplyw_data
  )

  dane <- bind_rows(dane_stan_wody, dane_temperatura_wody, dane_przeplyw) %>%
    filter(!is.na(wartosc), !is.na(data_pomiaru)) %>%
    distinct(id_stacji, parametr, data_pomiaru, .keep_all = TRUE)

  con <- get_con()
  on.exit(dbDisconnect(con), add = TRUE)

  znane_stacje <- dbGetQuery(con, "SELECT id_stacji FROM stacje;")$id_stacji
  nowe_stacje <- dane %>% distinct(id_stacji, .keep_all = TRUE) %>% filter(!(id_stacji %in% znane_stacje))
  nowe_stacje_na <- nowe_stacje %>% mutate(
    rzeka = na_if(rzeka, "-"),
    wojewodztwo = na_if(wojewodztwo, "-"),
    lon = na_if(lon, 0),
    lat = na_if(lat, 0)
  )

  if (nrow(nowe_stacje_na) > 0) {
    sql_values <- paste0(
      "(",
      paste(
        format_chr(nowe_stacje_na$id_stacji),
        format_chr(nowe_stacje_na$stacja),
        format_chr(nowe_stacje_na$rzeka),
        format_chr(nowe_stacje_na$wojewodztwo),
        format_num(nowe_stacje_na$lon),
        format_num(nowe_stacje_na$lat),
        format_num(nowe_stacje_na$rok_zalozenia_stacji),
        format_num(nowe_stacje_na$rzedna_zerawodowskazu),
        format_num(nowe_stacje_na$kilometr_biegu_rzeki),
        format_num(nowe_stacje_na$stan_alarmowy),
        format_num(nowe_stacje_na$stan_ostrzegawczy),
        sep = ", "
      ),
      ")"
    )

    sql_insert <- paste0(
      "INSERT INTO stacje (id_stacji, stacja, rzeka, wojewodztwo, lon, lat, rok_zalozenia_stacji, rzedna_zerawodowskazu, kilometr_biegu_rzeki, stan_alarmowy, stan_ostrzegawczy) VALUES\n",
      paste(sql_values, collapse = ",\n"),
      ";\n"
    )

    dbExecute(con, sql_insert)
    log_info("New {nrow(nowe_stacje_na)} stations added.")
  }

  if (nrow(dane) > 0) {
    sql_values <- paste0(
      "(",
      paste(
        format_chr(dane$id_stacji),
        format_chr(dane$parametr),
        format_chr(dane$data_pomiaru),
        format_num(dane$wartosc),
        sep = ", "
      ),
      ")"
    )

    sql_insert <- paste0(
      "INSERT INTO pomiary (id_stacji, parametr, data_pomiaru, wartosc) VALUES\n",
      paste(sql_values, collapse = ",\n"),
      "\nON CONFLICT (id_stacji, parametr, data_pomiaru) DO NOTHING;\n"
    )

    inserted <- dbExecute(con, sql_insert)
    log_info("New {nrow(inserted)} measurement data records added ({nrow(data)} processed).")
  }
}

log_info("IMGW API hydro data scraper started (interval: {interval}s)...")

repeat {
  tryCatch(
    run_cycle(),
    error = function(e) {
      log_error(conditionMessage(e))
    }
  )
  Sys.sleep(interval)
}