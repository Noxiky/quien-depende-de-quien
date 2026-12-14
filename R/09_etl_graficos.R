source("R/_comun.R")
library(ggplot2)
library(ggrepel)

r <- fread(file.path(dir_proc, "registro_etl.csv"))
r <- r[etapa != "0 países"]
r[, base := factor(base, levels = c("BACI", "FAOSTAT balances", "EIA", "panel"))]
r[, etiqueta := paste0(format(filas, big.mark = " "), "\n", nota)]
g <- ggplot(r, aes(etapa, filas, fill = base)) +
  geom_col(position = position_dodge2(preserve = "single"), width = 0.8) +
  geom_text(aes(label = format(filas, big.mark = " ")), position = position_dodge2(width = 0.8, preserve = "single"),
            vjust = -0.4, size = 3.2) +
  scale_y_log10(labels = scales::label_number(big.mark = " "), expand = expansion(mult = c(0, 0.12))) +
  scale_fill_manual(values = c(BACI = "#1565C0", `FAOSTAT balances` = "#2E7D32", EIA = "#C62828", panel = "#424242")) +
  labs(title = "Del dato crudo al panel: filas en cada etapa del ETL (escala logarítmica)",
       subtitle = "Extracción: archivos originales. Filtrado: solo sectores y años del estudio. Unión: país-año presente en las tres bases. Final: sin faltantes.",
       x = NULL, y = "Filas", fill = NULL,
       caption = "BACI: flujos exportador-importador-producto HS6. FAOSTAT: país-producto-elemento-año. EIA: series de energía. Panel: país-año.") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
ggsave(file.path(dir_fig, "01_embudo_etl.png"), g, width = 12, height = 6.5, dpi = 200, bg = "white")

p <- fread(file.path(dir_proc, "paises_equivalencias.csv"))
cob <- p[, .N, by = .(BACI = en_baci, FAO = en_fao, EIA = en_eia)]
cob[, combinacion := paste0(ifelse(BACI, "BACI", "—"), " · ", ifelse(FAO, "FAO", "—"), " · ", ifelse(EIA, "EIA", "—"))]
fuera <- p[en_baci & en_eia & !en_fao & !is.na(region)]$nombre
g <- ggplot(cob, aes(N, reorder(combinacion, N), fill = BACI & FAO & EIA)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = N), hjust = -0.3) +
  scale_fill_manual(values = c(`TRUE` = "#1565C0", `FALSE` = "grey65"), labels = c(`TRUE` = "entra al panel", `FALSE` = "queda fuera")) +
  labs(title = "Cruce de países entre bases (clave común: ISO3)",
       subtitle = paste0("En BACI y EIA pero sin hoja de balance FAO: ", paste(head(fuera, 22), collapse = ", "), if (length(fuera) > 22) "…" else ""),
       x = "Países", y = NULL, fill = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom", plot.subtitle = element_text(size = 8.5))
ggsave(file.path(dir_fig, "02_cruce_paises.png"), g, width = 12, height = 5, dpi = 200, bg = "white")

f <- melt(readRDS(file.path(dir_proc, "faltantes_por_variable.rds")), measure.vars = patterns("."), variable.name = "variable", value.name = "pct")
D <- readRDS(file.path(dir_proc, "diccionario.rds"))
f[, etiqueta := D$etiquetas[as.character(variable)]]
g <- ggplot(f, aes(100 * pct, reorder(etiqueta, pct))) +
  geom_col(fill = "#EF6C00", width = 0.6) +
  geom_text(aes(label = sprintf("%.1f %%", 100 * pct)), hjust = -0.2, size = 3.2) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Faltantes por variable antes de depurar el panel",
       subtitle = "Faltante = país sin consumo del grupo en ese año (la razón no está definida). Se eliminan esos país-año.",
       x = "% de país-año con dato faltante", y = NULL) +
  theme_minimal(base_size = 11)
ggsave(file.path(dir_fig, "03_faltantes.png"), g, width = 10, height = 6.5, dpi = 200, bg = "white")

v <- readRDS(file.path(dir_proc, "validacion_cereales.rds"))
v[, dif := idr_propio - idr_fao]
dentro <- mean(abs(v$dif) <= 2)
vv <- v[abs(idr_fao) <= 100 & abs(idr_propio) <= 100]
g <- ggplot(vv, aes(idr_fao, idr_propio)) +
  geom_abline(slope = 1, intercept = 0, colour = "#C62828", linetype = "dashed") +
  geom_point(alpha = 0.35, size = 1.4, colour = "#1565C0") +
  geom_point(data = vv[iso3 == "BOL"], colour = "black", size = 2.4) +
  geom_label_repel(data = vv[iso3 == "BOL" & anio == max(anio)], aes(label = "Bolivia"), size = 3.2) +
  annotate("label", x = -95, y = 95, hjust = 0, vjust = 1, size = 3.3, linewidth = 0, fill = "#F5F5F5",
           label = sprintf("Mediana de la diferencia: %.1f puntos\n%.0f %% de los país-año a ±2 puntos\nCorrelación (|valor| ≤ 100): %.3f\nn = %d país-año",
                           median(v$dif), 100 * dentro, cor(vv$idr_fao, vv$idr_propio), nrow(v))) +
  coord_equal(xlim = c(-100, 100), ylim = c(-100, 100)) +
  labs(title = "Validación: dependencia de importación de cereales, cálculo propio frente a FAO",
       subtitle = "(M − X) / (P + M − X) × 100 con sumas de 3 años. Negativo = exportador neto. Línea: coincidencia exacta.",
       x = "Publicado por FAO (Suite of Food Security Indicators)", y = "Calculado con las hojas de balance",
       caption = "Las diferencias grandes están en exportadores netos extremos (Paraguay, Guyana), donde el denominador es casi cero.") +
  theme_minimal(base_size = 11)
ggsave(file.path(dir_fig, "05_validacion_fao.png"), g, width = 9, height = 9, dpi = 200, bg = "white")
