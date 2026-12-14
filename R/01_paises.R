source("R/_comun.R")
library(countrycode)

baci <- fread(unzip(file.path(dir_raw, "baci", "BACI_HS12_V202601.zip"),
                    "country_codes_V202601.csv", exdir = tempdir()))
baci[country_iso3 == "S19", country_iso3 := "TWN"]
baci <- baci[!grepl("(...", country_name, fixed = TRUE)]
baci <- baci[country_iso3 %in% c(countrycode::codelist$iso3c, "TWN"),
             .(iso3 = country_iso3, baci_code = country_code)]

fao <- fread(unzip(file.path(dir_raw, "faostat", "FoodBalanceSheets_E_All_Data_(Normalized).zip"),
                   "FoodBalanceSheets_E_AreaCodes.csv", exdir = tempdir()), encoding = "Latin-1")
fao <- unique(fao)[`Area Code` < 5000]
fao[, m49 := as.integer(gsub("'", "", `M49 Code`))]
fao[, iso3 := countrycode(m49, "un", "iso3c", custom_match = c("158" = "TWN"))]
fao <- fao[`Area Code` != 351]
fao <- fao[!is.na(iso3), .(iso3, fao_code = `Area Code`, m49, nombre_fao = Area)]

eia_geo <- unique(sub('.*"geography":"([^"]*)".*', "\\1",
                      grep('"geography":"', readLines(unz(file.path(dir_raw, "energia", "EIA_INTL.zip"), "INTL.txt"), n = 30000), value = TRUE)))
eia <- data.table(iso3 = eia_geo[eia_geo %in% c(countrycode::codelist$iso3c, "TWN", "XKX")])

geo <- as.data.table(readxl::read_excel(file.path(dir_raw, "geografia", "geo_cepii.xls")))
geo <- unique(geo[, .(iso3, continente = continent, sin_litoral = landlocked, area_km2 = area)], by = "iso3")
geo[, iso3 := fcase(iso3 == "ROM", "ROU", iso3 == "ZAR", "COD", iso3 == "TMP", "TLS",
                    iso3 == "YUG", "SRB", iso3 == "PAL", "PSE", default = iso3)]

paises <- Reduce(function(a, b) merge(a, b, by = "iso3", all = TRUE),
                 list(baci[, en_baci := TRUE], fao[, en_fao := TRUE], eia[, en_eia := TRUE], geo))
for (v in c("en_baci", "en_fao", "en_eia")) set(paises, which(is.na(paises[[v]])), v, FALSE)
paises[, nombre := countrycode(iso3, "iso3c", "cldr.short.es", custom_match = c(TWN = "Taiwán", XKX = "Kosovo", FSM = "Micronesia"))]
paises[, region := countrycode(iso3, "iso3c", "region23", custom_match = c(TWN = "Eastern Asia", XKX = "Southern Europe"))]
paises[, en_las_tres := en_baci & en_fao & en_eia]
stopifnot(!anyDuplicated(paises$iso3))

fwrite(paises, file.path(dir_proc, "paises_equivalencias.csv"))
fwrite(paises[!(en_las_tres)], file.path(dir_proc, "paises_sin_cruce_completo.csv"))

paises[, .N, by = .(en_baci, en_fao, en_eia)][order(-N)]
paises[(en_las_tres) & is.na(continente)]

registro_etl("0 países", "equivalencias", paises[(en_las_tres), .N], "países presentes en BACI, FAO y EIA")
