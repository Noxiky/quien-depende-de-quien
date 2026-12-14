source("R/_comun.R")
paises <- fread(file.path(dir_proc, "paises_equivalencias.csv"))
fao_iso <- paises[(en_fao), .(fao_code, iso3)]

leer_zip <- function(zipf, patron, ...) {
  f <- grep(patron, unzip(zipf, list = TRUE)$Name, value = TRUE)[1]
  ruta <- unzip(zipf, f, exdir = dir_int)
  on.exit(unlink(ruta))
  fread(ruta, encoding = "Latin-1", ...)
}

fbs <- leer_zip(file.path(dir_raw, "faostat", "FoodBalanceSheets_E_All_Data_(Normalized).zip"), "All_Data",
                select = c("Area Code", "Item", "Element Code", "Year", "Value"))
setnames(fbs, c("fao_code", "item", "elemento", "anio", "valor"))
n_fbs <- nrow(fbs)

grupos <- c("Cereals - Excluding Beer" = "cereales", "Starchy Roots" = "raices",
            "Pulses" = "legumbres", "Vegetable Oils" = "aceites", "Vegetables" = "hortalizas",
            "Fruits - Excluding Wine" = "frutas", "Meat" = "carnes",
            "Milk - Excluding Butter" = "lacteos", "Eggs" = "huevos",
            "Fish, Seafood" = "pescado", "Sugar & Sweeteners" = "azucar",
            "Wheat and products" = "trigo", "Rice and products" = "arroz",
            "Maize and products" = "maiz", "Soyabeans" = "soya")
elementos <- c("5511" = "P", "5611" = "M", "5911" = "X", "5301" = "C", "661" = "kcal")

fbs <- fbs[item %in% names(grupos) & as.character(elemento) %in% names(elementos) & anio %in% anios]
fbs[, `:=`(grupo = grupos[item], var = elementos[as.character(elemento)])]
fbs <- merge(fbs, fao_iso, by = "fao_code")
alim <- dcast(fbs, iso3 + anio + grupo ~ var, value.var = "valor", fun.aggregate = sum)
for (v in c("P", "M", "X", "C", "kcal")) set(alim, which(is.na(alim[[v]])), v, 0)
alim <- alim[C > 0]

alim[, bal := balance(P, C)]
alim[, ssr := 100 * P / C]

base_grupos <- c("cereales", "raices", "legumbres", "aceites", "hortalizas", "frutas",
                 "carnes", "lacteos", "huevos", "pescado", "azucar")
total <- alim[grupo %in% base_grupos, .(bal = weighted.mean(bal, kcal, na.rm = TRUE)), by = .(iso3, anio)]
total[, grupo := "total_kcal"]

alim_ancho <- dcast(rbind(alim[, .(iso3, anio, grupo, bal)], total), iso3 + anio ~ paste0("alim_", grupo), value.var = "bal")
saveRDS(alim, file.path(dir_proc, "fao_alimentos_largo.rds"))
saveRDS(alim_ancho, file.path(dir_proc, "fao_alimentos.rds"))

fs <- leer_zip(file.path(dir_raw, "faostat", "Food_Security_Data_E_All_Data_(Normalized).zip"), "All_Data",
               select = c("Area Code", "Item", "Year", "Value"))
setnames(fs, c("fao_code", "item", "periodo", "valor"))
fs <- fs[grepl("Cereal import dependency", item)]
fs[, anio := as.integer(substr(periodo, 1, 4)) + 1L]
fs <- merge(fs[anio %in% anios], fao_iso, by = "fao_code")[, .(iso3, anio, idr_fao = as.numeric(valor))]

cer <- alim[grupo == "cereales"][order(iso3, anio)]
cer[, c("P3", "M3", "X3") := lapply(.SD, frollsum, n = 3, align = "center"), by = iso3, .SDcols = c("P", "M", "X")]
cer[, idr_propio := 100 * (M3 - X3) / (P3 + M3 - X3)]
valid <- merge(cer[, .(iso3, anio, idr_propio)], fs, by = c("iso3", "anio"))[!is.na(idr_propio) & !is.na(idr_fao)]
saveRDS(valid, file.path(dir_proc, "validacion_cereales.rds"))

pob <- leer_zip(file.path(dir_raw, "faostat", "FoodBalanceSheets_E_All_Data_(Normalized).zip"), "All_Data",
                select = c("Area Code", "Element Code", "Year", "Value"))
setnames(pob, c("fao_code", "elemento", "anio", "valor"))
pob <- merge(pob[elemento == 511 & anio %in% anios], fao_iso, by = "fao_code")[, .(iso3, anio, poblacion = valor * 1000)]
pob <- unique(pob, by = c("iso3", "anio"))
saveRDS(pob, file.path(dir_proc, "fao_poblacion.rds"))

lu <- leer_zip(file.path(dir_raw, "faostat", "Inputs_LandUse_E_All_Data_(Normalized).zip"), "All_Data",
               select = c("Area Code", "Item", "Element", "Year", "Value"))
setnames(lu, c("fao_code", "item", "elemento", "anio", "valor"))
tierra <- merge(lu[item == "Arable land" & elemento == "Area" & anio %in% anios], fao_iso, by = "fao_code")
tierra <- merge(tierra[, .(iso3, anio, ha = valor * 1000)], pob, by = c("iso3", "anio"))
tierra[, tierra_pc := ha / poblacion]
saveRDS(tierra[, .(iso3, anio, tierra_pc)], file.path(dir_proc, "fao_tierra.rds"))

registro_etl("1 extracción", "FAOSTAT balances", n_fbs, "filas país-producto-elemento-año, 2010-2023")
registro_etl("2 filtrado", "FAOSTAT balances", nrow(alim), "país-año-grupo de alimentos")
