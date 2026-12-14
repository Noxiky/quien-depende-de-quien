scripts <- c("R/00_descarga.R",
             "R/01_paises.R",
             "R/02_baci.R",
             "R/03_fao.R",
             "R/04_energia.R",
             "R/05_unir.R",
             "R/06_pca.R",
             "R/07_cluster.R",
             "R/07b_extensiones.R",
             "R/08_casos.R", "R/08b_dependencia.R",
             "R/09_etl_graficos.R")

if (file.exists("data/processed/registro_etl.csv")) file.remove("data/processed/registro_etl.csv")
for (s in scripts) {
  message("== ", s)
  source(s, local = new.env(), encoding = "UTF-8")
}
