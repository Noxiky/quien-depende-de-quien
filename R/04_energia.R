source("R/_comun.R")
library(jsonlite)

lineas <- readLines(unz(file.path(dir_raw, "energia", "EIA_INTL.zip"), "INTL.txt"))
n_eia <- length(lineas)
lineas <- grep('"series_id":"INTL\\.441[13578]-[12]-[A-Z]{3}-QBTU\\.A"', lineas, value = TRUE)

eia <- rbindlist(lapply(lineas, function(l) {
  s <- fromJSON(l)
  if (length(s$data) == 0) return(NULL)
  d <- as.data.table(s$data)
  data.table(serie = s$series_id, anio = as.integer(d[[1]]), valor = suppressWarnings(as.numeric(d[[2]])))
}))
eia[, c("fuente", "flujo", "iso3") := tstrsplit(sub("INTL\\.", "", serie), "-", keep = 1:3)]
eia[, fuente := c("4411" = "carbon", "4413" = "gas", "4415" = "petroleo",
                  "4417" = "nuclear", "4418" = "renovables")[fuente]]
eia[, flujo := fifelse(flujo == "1", "P", "C")]
eia <- eia[anio %in% anios]

en <- dcast(eia, iso3 + anio + fuente ~ flujo, value.var = "valor")
for (v in c("P", "C")) set(en, which(is.na(en[[v]])), v, 0)
tot <- en[, .(P = sum(P), C = sum(C)), by = .(iso3, anio)][, fuente := "total"]
en <- rbind(en, tot)
en[, bal := fifelse(P + C > 0, balance(P, C), 0)]
en <- merge(en, tot[, .(iso3, anio, C_total = C)], by = c("iso3", "anio"))
en[, peso := fifelse(C_total > 0, pmax(P, C) / C_total, 0)]
en[, bajo := fuente != "total" & peso < umbral_flujo]
en[(bajo), bal := 0]

energia <- dcast(en[fuente %in% c("petroleo", "gas", "carbon", "total")], iso3 + anio ~ paste0("ener_", fuente), value.var = "bal")
bajos <- dcast(en[fuente %in% c("petroleo", "gas", "carbon")], iso3 + anio ~ paste0("bajo_ener_", fuente), value.var = "bajo")
energia <- merge(energia, bajos, by = c("iso3", "anio"))
saveRDS(en, file.path(dir_proc, "eia_energia_largo.rds"))
saveRDS(energia, file.path(dir_proc, "eia_energia.rds"))

registro_etl("1 extracción", "EIA", n_eia, "series de energía internacional (todas)")
registro_etl("2 filtrado", "EIA", nrow(en), "país-año-fuente, producción y consumo")
