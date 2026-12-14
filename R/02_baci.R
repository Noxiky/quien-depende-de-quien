source("R/_comun.R")

zip_baci <- file.path(dir_raw, "baci", "BACI_HS12_V202601.zip")
tmp_baci <- file.path(dir_raw, "baci", "_tmp")
dir.create(tmp_baci, showWarnings = FALSE)

rango <- function(a, b) as.character(a:b)

mapa_hs <- rbindlist(list(
  data.table(prefijo = "10",   sector = "alimentos", producto = "cereales",          etapa = "producto"),
  data.table(prefijo = "12",   sector = "alimentos", producto = "oleaginosas",       etapa = "producto"),
  data.table(prefijo = "15",   sector = "alimentos", producto = "aceites",           etapa = "producto"),
  data.table(prefijo = "02",   sector = "alimentos", producto = "carnes",            etapa = "producto"),
  data.table(prefijo = "04",   sector = "alimentos", producto = "lacteos_huevos",    etapa = "producto"),
  data.table(prefijo = c("07", "08"), sector = "alimentos", producto = "frutas_hortalizas", etapa = "producto"),
  data.table(prefijo = "1701", sector = "alimentos", producto = "azucar",            etapa = "producto"),
  data.table(prefijo = "03",   sector = "alimentos", producto = "pescado",           etapa = "producto"),
  data.table(prefijo = "2709", sector = "energia",   producto = "petroleo",          etapa = "crudo"),
  data.table(prefijo = "2710", sector = "energia",   producto = "petroleo",          etapa = "refinado"),
  data.table(prefijo = "2711", sector = "energia",   producto = "gas",               etapa = "gas"),
  data.table(prefijo = c("2701", "2702", "2704"), sector = "energia", producto = "carbon", etapa = "carbon"),
  data.table(prefijo = c("3102", "3103", "3104", "3105"), sector = "insumos", producto = "fertilizantes", etapa = "insumo"),
  data.table(prefijo = "2601", sector = "mineria", producto = "hierro_acero", etapa = "mineral"),
  data.table(prefijo = rango(7201, 7207), sector = "mineria", producto = "hierro_acero", etapa = "metal"),
  data.table(prefijo = rango(7208, 7229), sector = "mineria", producto = "hierro_acero", etapa = "elaborado"),
  data.table(prefijo = "2603", sector = "mineria", producto = "cobre", etapa = "mineral"),
  data.table(prefijo = rango(7401, 7405), sector = "mineria", producto = "cobre", etapa = "metal"),
  data.table(prefijo = rango(7406, 7419), sector = "mineria", producto = "cobre", etapa = "elaborado"),
  data.table(prefijo = "2608", sector = "mineria", producto = "zinc", etapa = "mineral"),
  data.table(prefijo = rango(7901, 7903), sector = "mineria", producto = "zinc", etapa = "metal"),
  data.table(prefijo = rango(7904, 7907), sector = "mineria", producto = "zinc", etapa = "elaborado"),
  data.table(prefijo = "2607", sector = "mineria", producto = "plomo", etapa = "mineral"),
  data.table(prefijo = c("7801", "7802"), sector = "mineria", producto = "plomo", etapa = "metal"),
  data.table(prefijo = c("7804", "7806"), sector = "mineria", producto = "plomo", etapa = "elaborado"),
  data.table(prefijo = "2609", sector = "mineria", producto = "estano", etapa = "mineral"),
  data.table(prefijo = c("8001", "8002", "8003"), sector = "mineria", producto = "estano", etapa = "metal"),
  data.table(prefijo = "8007", sector = "mineria", producto = "estano", etapa = "elaborado"),
  data.table(prefijo = c("2606", "281820"), sector = "mineria", producto = "aluminio", etapa = "mineral"),
  data.table(prefijo = rango(7601, 7603), sector = "mineria", producto = "aluminio", etapa = "metal"),
  data.table(prefijo = rango(7604, 7616), sector = "mineria", producto = "aluminio", etapa = "elaborado"),
  data.table(prefijo = "2616", sector = "mineria", producto = "preciosos", etapa = "mineral"),
  data.table(prefijo = c("7106", "7108", "7110"), sector = "mineria", producto = "preciosos", etapa = "metal"),
  data.table(prefijo = c("7113", "7114"), sector = "mineria", producto = "preciosos", etapa = "elaborado"),
  data.table(prefijo = c("283691", "282520"), sector = "mineria", producto = "litio", etapa = "metal"),
  data.table(prefijo = "850760", sector = "mineria", producto = "litio", etapa = "elaborado")
))
fwrite(mapa_hs, file.path(dir_proc, "mapa_hs_sectores.csv"))

asignar <- function(k) {
  out <- data.table(k = k, sector = NA_character_, producto = NA_character_, etapa = NA_character_)
  for (n in c(6, 4, 2)) {
    m <- mapa_hs[nchar(prefijo) == n]
    hit <- m[match(substr(out$k, 1, n), m$prefijo)]
    vac <- is.na(out$sector) & !is.na(hit$sector)
    out[vac, `:=`(sector = hit$sector[vac], producto = hit$producto[vac], etapa = hit$etapa[vac])]
  }
  out
}

bec <- readxl::read_excel(file.path(dir_raw, "clasificaciones", "HS-SITC-BEC_Correlations_2022.xlsx"))
bec <- as.data.table(bec)[!is.na(HS12) & !is.na(BEC4), .(k = sprintf("%06d", as.integer(HS12)), bec4 = as.integer(BEC4))]
bec <- unique(bec, by = "k")
bec[, clase := fcase(bec4 %in% c(111, 112, 21, 31), "primario",
                     bec4 %in% c(121, 122, 22, 32), "procesado",
                     default = "otro")]

archivos <- sprintf("BACI_HS12_Y%d_V202601.csv", anios)
filas_crudas <- 0

for (a in archivos) {
  if (file.exists(file.path(dir_int, sub(".csv", ".rds", a, fixed = TRUE)))) next
  destino <- file.path(dir_int, sub(".csv", ".rds", a, fixed = TRUE))
  if (file.exists(destino)) next
  unzip(zip_baci, files = a, exdir = tmp_baci)
  x <- fread(file.path(tmp_baci, a), colClasses = list(character = "k", numeric = c("v", "q")),
             na.strings = c("NA", ""))
  unlink(file.path(tmp_baci, a))
  filas_crudas <- filas_crudas + nrow(x)

  sec <- asignar(unique(x$k))
  x <- merge(x, sec, by = "k", all.x = TRUE)
  x[bec, clase := i.clase, on = "k"]

  clase_exp <- x[, .(v = sum(v)), by = .(t, i, clase)]
  sectores  <- x[!is.na(sector), .(v = sum(v), q = sum(q, na.rm = TRUE)), by = .(t, i, j, sector, producto, etapa)]
  mineria_k <- x[sector == "mineria", .(t, i, j, k, producto, etapa, v, q)]

  saveRDS(list(n = nrow(x), clase_exp = clase_exp, sectores = sectores, mineria_k = mineria_k), destino)
  message(a, ": ", format(nrow(x), big.mark = " "), " flujos; ", nrow(sectores), " filas sector")
  rm(x); gc()
}

partes <- lapply(file.path(dir_int, sub(".csv", ".rds", archivos, fixed = TRUE)), readRDS)
n_flujos  <- sum(sapply(partes, `[[`, "n"))
clase_exp <- rbindlist(lapply(partes, `[[`, "clase_exp"))
sectores  <- rbindlist(lapply(partes, `[[`, "sectores"))
mineria_k <- rbindlist(lapply(partes, `[[`, "mineria_k"))
rm(partes)

uv <- mineria_k[t %between% c(2015, 2019) & !is.na(q) & q > 0, .(uv = sum(v) / sum(q)), by = k]
mineria_k[uv, uv := i.uv, on = "k"]
mineria_k[, v_const := fifelse(!is.na(q) & q > 0 & !is.na(uv), q * uv, v)]
mineria_etapa <- mineria_k[, .(v_const = sum(v_const)), by = .(t, i, j, producto, etapa)]

saveRDS(clase_exp, file.path(dir_proc, "baci_clase_exportaciones.rds"))
saveRDS(sectores, file.path(dir_proc, "baci_sectores_bilateral.rds"))
saveRDS(mineria_etapa, file.path(dir_proc, "baci_mineria_etapas_bilateral.rds"))

registro_etl("1 extracción", "BACI", n_flujos, "flujos exportador-importador-producto, 2012-2023")
registro_etl("2 filtrado", "BACI", nrow(sectores), "pares país-socio por sector y etapa")
