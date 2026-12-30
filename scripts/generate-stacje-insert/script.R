library(jsonlite)
library(tidyverse)

stacje <- read_csv(
  "https://danepubliczne.imgw.pl/data/dane_pomiarowo_obserwacyjne/dane_hydrologiczne/lista_stacji_hydro.csv",
  col_names = c("id_stacji", "stacja", "rzeka", "kod_hydro"),
  col_types = "c",
  locale = locale(encoding = "WINDOWS-1250")
)

format_chr <- function(x) {
  paste0("'", gsub("'", "''", x), "'")
}

sql_values <- paste0(
  "(",
  paste(
    format_chr(stacje$id_stacji),
    format_chr(stacje$stacja),
    format_chr(stacje$rzeka),
    format_chr(stacje$kod_hydro),
    sep = ", "
  ),
  ")"
)

sql_insert <- paste0(
  "SET client_encoding = 'UTF8';\n",
  "INSERT INTO stacje (id_stacji, stacja, rzeka, kod_hydro) VALUES\n",
  paste(sql_values, collapse = ",\n"),
  ";\n"
)

writeLines(sql_insert, "1_insert.sql")