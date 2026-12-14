source("R/_comun.R")
paises <- fread(file.path(dir_proc, "paises_equivalencias.csv"))
cod <- paises[(en_baci), .(baci_code, iso3)]

sectores  <- readRDS(file.path(dir_proc, "baci_sectores_bilateral.rds"))
mineria   <- readRDS(file.path(dir_proc, "baci_mineria_etapas_bilateral.rds"))
clase_exp <- readRDS(file.path(dir_proc, "baci_clase_exportaciones.rds"))

a_iso <- function(d) {
  d <- merge(d, cod[, .(i = baci_code, exp = iso3)], by = "i")
  if ("j" %in% names(d)) d <- merge(d, cod[, .(j = baci_code, imp = iso3)], by = "j")
  d
}
sectores <- a_iso(sectores)
mineria  <- a_iso(mineria)
clase_exp <- a_iso(clase_exp)

tot_x <- sectores[, .(X = sum(v)), by = .(iso3 = exp, t)]
tot_m <- sectores[, .(M = sum(v)), by = .(iso3 = imp, t)]
total_pais <- merge(tot_x, tot_m, by = c("iso3", "t"), all = TRUE)
total_pais[is.na(X), X := 0][is.na(M), M := 0][, total := X + M][, c("X", "M") := NULL]

saldo <- function(d, valor, grupo, ref = "v") {
  x <- d[, .(X = sum(get(valor)), Xr = sum(get(ref))), by = c("exp", "t", grupo)]
  m <- d[, .(M = sum(get(valor)), Mr = sum(get(ref))), by = c("imp", "t", grupo)]
  setnames(x, "exp", "iso3"); setnames(m, "imp", "iso3")
  s <- merge(x, m, by = c("iso3", "t", grupo), all = TRUE)
  for (v in c("X", "M", "Xr", "Mr")) set(s, which(is.na(s[[v]])), v, 0)
  s <- merge(s, total_pais, by = c("iso3", "t"))
  s[, ntb := balance(X, M)]
  s[, bajo := (Xr + Mr) < umbral_comercio * total]
  s[(bajo), ntb := 0]
  s
}

en <- saldo(sectores[sector == "energia" & etapa %in% c("crudo", "refinado")], "v", "etapa")
fe <- saldo(sectores[sector == "insumos"], "v", "producto")
mi <- saldo(mineria, "v_const", "etapa", ref = "v_const")

comercio <- Reduce(function(a, b) merge(a, b, by = c("iso3", "t"), all = TRUE), list(
  dcast(en, iso3 + t ~ paste0("cad_", etapa), value.var = "ntb"),
  fe[, .(iso3, t, ins_fertilizantes = ntb)],
  dcast(mi, iso3 + t ~ paste0("min_", etapa), value.var = "ntb"),
  dcast(en, iso3 + t ~ paste0("bajo_cad_", etapa), value.var = "bajo"),
  fe[, .(iso3, t, bajo_ins_fertilizantes = bajo)],
  dcast(mi, iso3 + t ~ paste0("bajo_min_", etapa), value.var = "bajo")
))

hhi <- function(d, pais, socio) {
  s <- d[, .(v = sum(v)), by = c(pais, socio, "t")]
  s[, w := v / sum(v), by = c(pais, "t")]
  s[, .(hhi = sum(w^2)), by = c(pais, "t")]
}
h_prov <- hhi(sectores, "imp", "exp"); setnames(h_prov, c("iso3", "t", "conc_proveedores"))
h_comp <- hhi(sectores, "exp", "imp"); setnames(h_comp, c("iso3", "t", "conc_compradores"))

prim <- dcast(clase_exp[clase %in% c("primario", "procesado")], exp + t ~ clase, value.var = "v", fun.aggregate = sum)
prim <- prim[, .(iso3 = exp, t, exp_primario = primario / (primario + procesado))]

comercio <- Reduce(function(a, b) merge(a, b, by = c("iso3", "t"), all = TRUE), list(comercio, h_prov, h_comp, prim))
setnames(comercio, "t", "anio")
for (v in c("cad_crudo", "cad_refinado", "ins_fertilizantes", "min_mineral", "min_metal", "min_elaborado"))
  set(comercio, which(is.na(comercio[[v]])), v, 0)
banderas <- grep("^bajo_", names(comercio), value = TRUE)
for (v in banderas) set(comercio, which(is.na(comercio[[v]])), v, TRUE)

saveRDS(sectores, file.path(dir_proc, "baci_sectores_bilateral_iso.rds"))

alim    <- readRDS(file.path(dir_proc, "fao_alimentos.rds"))
energia <- readRDS(file.path(dir_proc, "eia_energia.rds"))
tierra  <- readRDS(file.path(dir_proc, "fao_tierra.rds"))
pob     <- readRDS(file.path(dir_proc, "fao_poblacion.rds"))

ampliado <- Reduce(function(a, b) merge(a, b, by = c("iso3", "anio"), all.x = TRUE), list(merge(energia, comercio[anio %in% anios], by = c("iso3", "anio")), alim))
panel <- Reduce(function(a, b) merge(a, b, by = c("iso3", "anio")), list(alim, energia, comercio[anio %in% anios]))
panel <- merge(panel, pob, by = c("iso3", "anio"), all.x = TRUE)
panel <- merge(panel, tierra, by = c("iso3", "anio"), all.x = TRUE)
panel <- merge(panel, paises[, .(iso3, nombre, continente, sin_litoral, region)], by = "iso3", all.x = TRUE)
n_union <- nrow(panel)

activas <- c("alim_cereales", "alim_raices", "alim_aceites", "alim_hortalizas", "alim_frutas",
             "alim_carnes", "alim_lacteos", "alim_pescado", "alim_azucar",
             "ener_petroleo", "ener_gas", "ener_carbon",
             "cad_crudo", "cad_refinado",
             "min_mineral", "min_metal", "min_elaborado",
             "ins_fertilizantes",
             "conc_proveedores", "conc_compradores", "exp_primario")
suplementarias <- c("alim_total_kcal", "alim_trigo", "alim_arroz", "alim_maiz", "alim_soya",
                    "ener_total", "log_poblacion", "tierra_pc")

setorder(panel, iso3, anio)
suaviza <- function(x) {
  m <- cbind(shift(x, 1), x, shift(x, -1, type = "lead"))
  out <- rowMeans(m, na.rm = TRUE)
  out[is.nan(out)] <- NA
  out
}
num <- intersect(c(activas, setdiff(suplementarias, "log_poblacion"), "poblacion"), names(panel))
panel[, (num) := lapply(.SD, suaviza), by = iso3, .SDcols = num]
panel[, log_poblacion := log10(poblacion)]
panel[, trienio := fcase(anio %between% c(2012, 2014), "2012-14",
                         anio %between% c(2017, 2019), "2017-19",
                         anio %between% c(2021, 2023), "2021-23",
                         default = "intermedio")]

ampliado <- merge(ampliado, pob, by = c("iso3", "anio"), all.x = TRUE)
ampliado <- merge(ampliado, paises[, .(iso3, nombre, continente, sin_litoral, region)], by = "iso3", all.x = TRUE)
setorder(ampliado, iso3, anio)
num_a <- intersect(c(activas, "poblacion"), names(ampliado))
ampliado[, (num_a) := lapply(.SD, suaviza), by = iso3, .SDcols = num_a]
ampliado[, trienio := panel$trienio[match(anio, panel$anio)]]
ampliado <- ampliado[rowSums(is.na(ampliado[, ..activas])) < length(activas)]
saveRDS(ampliado, file.path(dir_proc, "panel_ampliado.rds"))

faltan <- panel[, lapply(.SD, function(x) mean(is.na(x))), .SDcols = activas]
saveRDS(faltan, file.path(dir_proc, "faltantes_por_variable.rds"))
panel <- panel[complete.cases(panel[, ..activas])]
panel[is.na(continente) & iso3 == "MNE", `:=`(continente = "Europe", sin_litoral = 0)]
panel[, sin_litoral := factor(sin_litoral, levels = c(0, 1), labels = c("con litoral", "sin litoral"))]

saveRDS(list(panel = panel, activas = activas, suplementarias = suplementarias), file.path(dir_proc, "panel.rds"))
fwrite(panel, file.path(dir_proc, "panel_pais_anio.csv"))

registro_etl("3 unión", "panel", n_union, "país-año presentes en FAO, EIA y BACI")
registro_etl("4 final", "panel", nrow(panel), paste(uniqueN(panel$iso3), "países x", length(anios), "años, sin faltantes"))
