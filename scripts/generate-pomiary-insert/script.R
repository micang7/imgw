library(tidyverse)
library(rvest)

tmp_zip <- tempfile(fileext = ".zip")
tmp_dir <- tempdir()
stacje = NULL
writeLines("SET client_encoding = 'UTF8';\n", "4_insert.sql")

format_chr <- function(x) {
  ifelse(is.na(x), "NULL", paste0("'", gsub("'", "''", x), "'"))
}

format_num <- function(x) {
  ifelse(is.na(x), "NULL", x)
}

for (rok in 1951:2025) {
  dir_url <- paste0("https://danepubliczne.imgw.pl/data/dane_pomiarowo_obserwacyjne/dane_hydrologiczne/dobowe/", rok, "/")
  
  zips <- read_html(dir_url) %>% html_elements("a") %>% html_attr("href") %>%
            str_subset(paste0("^codz_", rok, ".*\\.zip$"))
  
  for (zip in zips) {
    zip_url <- paste0(dir_url, zip)
    print(zip_url)
    
    download.file(zip_url, destfile = tmp_zip, mode = "wb", quiet = TRUE)
    file <- unzip(tmp_zip, exdir = tmp_dir)[1]

    content <- tryCatch(
      readLines(file(file, encoding = "WINDOWS-1250"), warn = TRUE),
      warning = function(w) NULL,
      error = function(e) NULL
    )
    if (is.null(content)) {
      content <- readLines(file(file, encoding = "UTF-8"), warn = FALSE)
    }
    content <- gsub(";", ",", content, fixed = TRUE)
    content <- gsub("\"", "", content, fixed = TRUE)
    writeLines(content, file, useBytes = TRUE)

    pomiary <- read_csv(
      file,
      col_names = c("id_stacji", "stacja", "rzeka", "rok_hydrologiczny", "miesiac_hydrologiczny", "dzien", "stan_wody", "przeplyw", "temperatura_wody", "miesiac_kalendarzowy"),
      col_types = cols(
          id_stacji             = col_character(),
          stacja                = col_character(),
          rzeka                 = col_character(),
          rok_hydrologiczny     = col_integer(),
          miesiac_hydrologiczny = col_integer(),
          dzien                 = col_integer(),
          stan_wody             = col_double(),
          przeplyw              = col_double(),
          temperatura_wody      = col_double(),
          miesiac_kalendarzowy  = col_integer()
      )
    )

    pomiary_na <- pomiary %>% mutate(
      stan_wody = na_if(stan_wody, 9999),
      przeplyw = na_if(przeplyw, 99999.999),
      temperatura_wody = na_if(temperatura_wody, 99.9),
      data_pomiaru = sprintf(
        "%04d-%02d-%02d 00:00:00",
        if_else(miesiac_hydrologiczny <= 2L, rok_hydrologiczny - 1L, rok_hydrologiczny),
        if_else(miesiac_hydrologiczny <= 2L, miesiac_hydrologiczny + 10L, miesiac_hydrologiczny - 2L),
        dzien
      )
    )

    pomiary_na_stan_wody = pomiary_na %>% mutate(
      parametr = "stan_wody",
      wartosc = stan_wody
    )
    pomiary_na_temperatura_wody = pomiary_na %>% mutate(
      parametr = "temperatura_wody",
      wartosc = temperatura_wody
    )
    pomiary_na_przeplyw = pomiary_na %>% mutate(
      parametr = "przeplyw",
      wartosc = przeplyw
    )

    pomiary_na <- bind_rows(pomiary_na_stan_wody, pomiary_na_temperatura_wody, pomiary_na_przeplyw) %>%
      filter(!is.na(wartosc), !is.na(data_pomiaru)) %>%
      distinct(id_stacji, parametr, data_pomiaru, .keep_all = TRUE)
    
    stacje <- bind_rows(stacje, pomiary_na %>% select(id_stacji, stacja, rzeka)) %>% distinct(id_stacji, .keep_all = TRUE)
    
    sql_values <- paste0(
      "(",
      paste(
          format_chr(pomiary_na$id_stacji),
          format_chr(pomiary_na$parametr),
          format_chr(pomiary_na$data_pomiaru),
          format_num(pomiary_na$wartosc),
          sep = ", "
      ),
      ")"
    )

    sql_insert <- paste0(
      "INSERT INTO pomiary (id_stacji, parametr, data_pomiaru, wartosc) VALUES\n",
      paste(sql_values, collapse = ",\n"),
      "\nON CONFLICT (id_stacji, parametr, data_pomiaru) DO NOTHING;\n"
    )

    cat(sql_insert, file = "4_insert.sql", append = TRUE)
  }
}

sql_values <- paste0(
  "(",
  paste(
    format_chr(stacje$id_stacji),
    format_chr(stacje$stacja),
    format_chr(stacje$rzeka),
    sep = ", "
  ),
  ")"
)

sql_insert <- paste0(
  "SET client_encoding = 'UTF8';\n",
  "INSERT INTO stacje (id_stacji, stacja, rzeka) VALUES\n",
  paste(sql_values, collapse = ",\n"),
  "\nON CONFLICT (id_stacji) DO UPDATE SET\n",
  "  stacja = COALESCE(stacje.stacja, EXCLUDED.stacja),\n",
  "  rzeka = COALESCE(stacje.rzeka, EXCLUDED.rzeka);\n"
)

writeLines(sql_insert, "3_upsert.sql")