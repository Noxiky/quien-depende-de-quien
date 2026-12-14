options(timeout = 3600)

bases <- tibble::tribble(
  ~carpeta,          ~archivo,                                                  ~url,
  "baci",            "BACI_HS12_V202601.zip",                                   "https://www.cepii.fr/DATA_DOWNLOAD/baci/data/BACI_HS12_V202601.zip",
  "faostat",         "FoodBalanceSheets_E_All_Data_(Normalized).zip",           "https://bulks-faostat.fao.org/production/FoodBalanceSheets_E_All_Data_(Normalized).zip",
  "faostat",         "Food_Security_Data_E_All_Data_(Normalized).zip",          "https://bulks-faostat.fao.org/production/Food_Security_Data_E_All_Data_(Normalized).zip",
  "faostat",         "Inputs_LandUse_E_All_Data_(Normalized).zip",              "https://bulks-faostat.fao.org/production/Inputs_LandUse_E_All_Data_(Normalized).zip",
  "energia",         "EIA_INTL.zip",                                            "https://api.eia.gov/bulk/INTL.zip",
  "mineria",         "WMD2026_6.4_produccion_por_pais_y_mineral.xlsx",          "https://www.bmf.gv.at/dam/jcr:ed3d811d-6edd-4bf9-b564-40cacaedac94/6.4.%20Production_of_Mineral_Raw_Materials_of_individual_Countries_by_Minerals.xlsx",
  "geografia",       "geo_cepii.xls",                                           "http://www.cepii.fr/distance/geo_cepii.xls",
  "clasificaciones", "HS-SITC-BEC_Correlations_2022.xlsx",                      "https://unstats.un.org/unsd/classifications/Econ/tables/HS-SITC-BEC%20Correlations_2022.xlsx",
  "clasificaciones", "BECCodeandDescription.xlsx",                              "https://unstats.un.org/unsd/classifications/Econ/Download/In%20Text/BECCodeandDescription.xlsx"
)

for (i in seq_len(nrow(bases))) {
  dir.create(file.path("data/raw", bases$carpeta[i]), recursive = TRUE, showWarnings = FALSE)
  destino <- file.path("data/raw", bases$carpeta[i], bases$archivo[i])
  if (!file.exists(destino)) download.file(bases$url[i], destino, mode = "wb")
}

file.info(list.files("data/raw", recursive = TRUE, full.names = TRUE))[, "size", drop = FALSE]
