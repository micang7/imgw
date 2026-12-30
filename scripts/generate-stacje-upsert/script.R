library(jsonlite)
library(tidyverse)

dane <- fromJSON("https://danepubliczne.imgw.pl/api/data/hydro/")

stacje <- dane %>% transmute(
  id_stacji             = as.character(id_stacji),
  stacja                = as.character(stacja),
  rzeka                 = as.character(rzeka),
  wojewodztwo           = as.character(wojewodztwo),
  lon                   = as.numeric(lon),
  lat                   = as.numeric(lat),
  rok_zalozenia_stacji  = as.integer(rok_zalozenia_stacji),
  rzedna_zerawodowskazu = as.numeric(rzedna_zerawodowskazu),
  kilometr_biegu_rzeki  = as.numeric(kilometr_biegu_rzeki),
  stan_alarmowy         = as.integer(stan_alarmowy),
  stan_ostrzegawczy     = as.integer(stan_ostrzegawczy)
)

stacje_na <- stacje %>% mutate(
  rzeka = na_if(rzeka, "-"),
  wojewodztwo = na_if(wojewodztwo, "-"),
  lon = na_if(lon, 0),
  lat = na_if(lat, 0)
)

format_chr <- function(x) {
  ifelse(is.na(x), "NULL", paste0("'", gsub("'", "''", x), "'"))
}

format_num <- function(x) {
  ifelse(is.na(x), "NULL", x)
}

sql_values <- paste0(
  "(",
  paste(
    format_chr(stacje_na$id_stacji),
    format_chr(stacje_na$stacja),
    format_chr(stacje_na$rzeka),
    format_chr(stacje_na$wojewodztwo),
    format_num(stacje_na$lon),
    format_num(stacje_na$lat),
    format_num(stacje_na$rok_zalozenia_stacji),
    format_num(stacje_na$rzedna_zerawodowskazu),
    format_num(stacje_na$kilometr_biegu_rzeki),
    format_num(stacje_na$stan_alarmowy),
    format_num(stacje_na$stan_ostrzegawczy),
    sep = ", "
  ),
  ")"
)

sql_insert <- paste0(
  "SET client_encoding = 'UTF8';\n",
  "INSERT INTO stacje (id_stacji, stacja, rzeka, wojewodztwo, lon, lat, rok_zalozenia_stacji, rzedna_zerawodowskazu, kilometr_biegu_rzeki, stan_alarmowy, stan_ostrzegawczy) VALUES\n",
  paste(sql_values, collapse = ",\n"),
  "\nON CONFLICT (id_stacji) DO UPDATE SET\n",
  "  stacja = COALESCE(stacje.stacja, EXCLUDED.stacja),\n",
  "  rzeka = COALESCE(stacje.rzeka, EXCLUDED.rzeka),\n",
  "  wojewodztwo = COALESCE(stacje.wojewodztwo, EXCLUDED.wojewodztwo),\n",
  "  lon = COALESCE(stacje.lon, EXCLUDED.lon),\n",
  "  lat = COALESCE(stacje.lat, EXCLUDED.lat),\n",
  "  rok_zalozenia_stacji = COALESCE(stacje.rok_zalozenia_stacji, EXCLUDED.rok_zalozenia_stacji),\n",
  "  rzedna_zerawodowskazu = COALESCE(stacje.rzedna_zerawodowskazu, EXCLUDED.rzedna_zerawodowskazu),\n",
  "  kilometr_biegu_rzeki = COALESCE(stacje.kilometr_biegu_rzeki, EXCLUDED.kilometr_biegu_rzeki),\n",
  "  stan_alarmowy = COALESCE(stacje.stan_alarmowy, EXCLUDED.stan_alarmowy),\n",
  "  stan_ostrzegawczy = COALESCE(stacje.stan_ostrzegawczy, EXCLUDED.stan_ostrzegawczy);\n"
)

writeLines(sql_insert, "2_upsert.sql")