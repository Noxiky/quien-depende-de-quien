library(data.table)

anios      <- 2012:2023
trienios   <- c("2012-14" = 2013, "2017-19" = 2018, "2021-23" = 2022)
dir_raw    <- "data/raw"
dir_int    <- "data/interim"
dir_proc   <- "data/processed"
dir_fig    <- "fig"
for (d in c(dir_int, dir_proc, dir_fig)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

balance <- function(a, b) {
  out <- (a - b) / (a + b)
  out[!is.finite(out)] <- NA
  out
}

ssr_desde_balance <- function(b) 100 * (1 + b) / (1 - b)

nivel_ssr <- function(ssr) {
  cut(ssr, c(-Inf, 30, 80, 100, Inf), right = FALSE,
      labels = c("< 30 %", "30-80 %", "80-100 %", ">= 100 %"))
}

paises_destacados <- c("BOL", "MNG", "RUS", "CHN", "USA", "BRA", "ARG", "PRY", "KAZ",
                       "JPN", "KOR", "SGP", "SAU", "IND", "DEU", "AUS", "CHL", "PER",
                       "NGA", "EGY", "NOR", "NLD")

umbral_flujo <- 0.01
umbral_comercio <- 0.001

paises_especiales <- c("BOL", "MNG", "RUS")

registro_etl <- function(etapa, base, filas, nota = "") {
  f <- file.path(dir_proc, "registro_etl.csv")
  r <- data.table(etapa = etapa, base = base, filas = filas, nota = nota)
  if (file.exists(f)) r <- rbind(fread(f), r)
  fwrite(unique(r, by = c("etapa", "base"), fromLast = TRUE), f)
}
