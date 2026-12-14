source("R/_comun.R")
library(FactoMineR)
library(factoextra)
library(ggplot2)
library(ggrepel)
library(patchwork)
library(corrplot)

L <- readRDS(file.path(dir_proc, "panel.rds"))
panel <- L$panel; activas <- L$activas

etiquetas <- c(alim_cereales = "Cereales", alim_raices = "Raíces y tubérculos", alim_aceites = "Aceites vegetales",
               alim_hortalizas = "Hortalizas", alim_frutas = "Frutas", alim_carnes = "Carnes",
               alim_lacteos = "Lácteos", alim_pescado = "Pescado", alim_azucar = "Azúcar",
               ener_petroleo = "Petróleo", ener_gas = "Gas natural", ener_carbon = "Carbón",
               cad_crudo = "Crudo (saldo)", cad_refinado = "Refinados (saldo)",
               min_mineral = "Minerales (saldo)", min_metal = "Metales (saldo)", min_elaborado = "Metal elaborado (saldo)",
               ins_fertilizantes = "Fertilizantes (saldo)",
               conc_proveedores = "Concentración de proveedores", conc_compradores = "Concentración de compradores",
               exp_primario = "% primario en exportaciones")
bloque <- c(rep("Alimentos (autosuficiencia)", 9), rep("Energía (autosuficiencia)", 3),
            rep("Cadena del petróleo", 2), rep("Cadena minera", 3), "Insumos",
            rep("Concentración y valor agregado", 3))
names(bloque) <- activas
colores_bloque <- c("Alimentos (autosuficiencia)" = "#2E7D32", "Energía (autosuficiencia)" = "#C62828",
                    "Cadena del petróleo" = "#EF6C00", "Cadena minera" = "#6D4C41",
                    "Insumos" = "#7B1FA2", "Concentración y valor agregado" = "#1565C0")
saveRDS(list(etiquetas = etiquetas, bloque = bloque, colores_bloque = colores_bloque), file.path(dir_proc, "diccionario.rds"))

X <- as.data.frame(panel[, ..activas])
names(X) <- etiquetas[activas]
rownames(X) <- paste(panel$iso3, panel$anio)

png(file.path(dir_fig, "04_correlaciones.png"), width = 2000, height = 2000, res = 220)
corrplot(cor(X), method = "color", type = "lower", order = "hclust", tl.col = "black", tl.cex = 0.75,
         addCoef.col = "grey20", number.cex = 0.45, col = COL2("RdBu", 200),
         title = sprintf("Correlaciones entre las %d variables activas (%d país-año)", length(activas), nrow(panel)), mar = c(0, 0, 2, 0))
dev.off()

pca <- PCA(X, scale.unit = TRUE, ncp = 10, graph = FALSE)
eig <- as.data.table(pca$eig, keep.rownames = "comp")
setnames(eig, c("comp", "valor_propio", "pct", "pct_acum"))
eig[, dim := seq_len(.N)]
m_ret <- sum(eig$valor_propio > 1)

lectura <- c("Dim 1" = "autosuficiencia alimentaria e industria metálica (+) ↔ pocos compradores (−)",
             "Dim 2" = "exportador de recursos naturales (+) ↔ importador de insumos con industria (−)",
             "Dim 3" = "potencia petrolera: crudo, refinados y fertilizantes (+)")

g <- ggplot(eig[dim <= 12], aes(factor(dim), pct)) +
  geom_col(aes(fill = dim <= m_ret), width = 0.7) +
  geom_line(aes(y = pct_acum / 4, group = 1), colour = "grey30") +
  geom_point(aes(y = pct_acum / 4), colour = "grey30") +
  geom_text(aes(label = sprintf("%.1f", pct)), vjust = 1.6, size = 3.2, colour = "white") +
  geom_label(aes(y = pct_acum / 4, label = sprintf("%.0f %%", pct_acum)), vjust = -0.5, size = 2.9, colour = "grey30", linewidth = 0) +
  scale_fill_manual(values = c(`TRUE` = "#1565C0", `FALSE` = "grey75"),
                    labels = c(`TRUE` = paste0("retenidos (valor propio > 1): ", m_ret), `FALSE` = "descartados")) +
  scale_y_continuous("% de varianza", sec.axis = sec_axis(~ . * 4, name = "% acumulado")) +
  labs(x = "Componente", fill = NULL,
       title = "Varianza explicada por componente",
       subtitle = paste0("Dim 1: ", lectura[1], "\nDim 2: ", lectura[2], " · Dim 3: ", lectura[3]),
       caption = sprintf("PCA sobre matriz de correlación, %d variables, %d país-año (%d países, 2012-2023).",
                         length(activas), nrow(panel), uniqueN(panel$iso3))) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave(file.path(dir_fig, "06_1_varianza_explicada.png"), g, width = 10, height = 6.5, dpi = 200, bg = "white")

circulo <- function(ejes) {
  fviz_pca_var(pca, axes = ejes, col.var = factor(bloque), palette = unname(colores_bloque[levels(factor(bloque))]),
               repel = TRUE, labelsize = 3.2, arrowsize = 0.4) +
    labs(title = paste0("Círculo de correlaciones · Dim ", ejes[1], " y Dim ", ejes[2]),
         subtitle = paste0("Dim ", ejes[1], ": ", lectura[ejes[1]], "\nDim ", ejes[2], ": ", lectura[ejes[2]]),
         x = sprintf("Dim %d (%.1f %%)", ejes[1], eig$pct[ejes[1]]),
         y = sprintf("Dim %d (%.1f %%)", ejes[2], eig$pct[ejes[2]]), colour = "Bloque") +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom") +
    guides(colour = guide_legend(nrow = 2))
}
ggsave(file.path(dir_fig, "06_2_circulo_dim1_dim2.png"), circulo(c(1, 2)), width = 10, height = 10, dpi = 200, bg = "white")
ggsave(file.path(dir_fig, "06_3_circulo_dim1_dim3.png"), circulo(c(1, 3)), width = 10, height = 10, dpi = 200, bg = "white")

contrib <- as.data.table(pca$var$contrib[, 1:3], keep.rownames = "variable")
contrib <- melt(contrib, id.vars = "variable", variable.name = "dim", value.name = "contrib")
contrib[, bloque := bloque[match(variable, etiquetas)]]
contrib[, signo := sign(pca$var$coord[cbind(match(variable, rownames(pca$var$coord)), as.integer(sub("Dim.", "", dim)))])]
contrib[, dim := factor(dim, labels = paste0("Dim ", 1:3, ": ", c("alimentos e industria", "recursos naturales", "petróleo")))]
g <- ggplot(contrib, aes(contrib, reorder(variable, contrib), fill = bloque)) +
  geom_col() +
  geom_vline(xintercept = 100 / length(activas), linetype = "dashed") +
  geom_text(aes(label = ifelse(contrib > 100 / length(activas), ifelse(signo > 0, "+", "−"), "")), hjust = -0.4, size = 4) +
  facet_wrap(~dim, scales = "free_y") +
  scale_fill_manual(values = colores_bloque) +
  labs(x = "Contribución (%)", y = NULL, fill = NULL,
       title = "Qué variables construyen cada componente",
       subtitle = sprintf("Línea punteada: contribución esperada si todas aportaran igual (100/%d). El signo indica hacia qué lado del eje empuja.", length(activas))) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave(file.path(dir_fig, "06_4_contribuciones.png"), g, width = 14, height = 7, dpi = 200, bg = "white")

coords <- cbind(panel[, .(iso3, nombre, anio, trienio, continente, sin_litoral)], as.data.table(pca$ind$coord[, 1:m_ret]))
setnames(coords, paste0("Dim.", 1:m_ret), paste0("D", 1:m_ret))

saveRDS(list(pca = pca, eig = eig, m_ret = m_ret, coords = coords, lectura = lectura), file.path(dir_proc, "pca.rds"))

orden_b <- order(match(bloque, unique(bloque)))
Xb <- X[, orden_b]
bloques <- unique(bloque[orden_b])
afm <- MFA(Xb, group = as.numeric(table(factor(bloque[orden_b], levels = bloques))),
           type = rep("s", length(bloques)), name.group = bloques, ncp = 10, graph = FALSE)
eig_afm <- as.data.table(afm$eig, keep.rownames = "comp")
setnames(eig_afm, c("comp", "valor_propio", "pct", "pct_acum"))
eig_afm[, dim := seq_len(.N)]
m_afm <- sum(eig_afm$valor_propio > 1)
lectura_afm <- c("Dim 1" = "exportador primario y concentrado (+) ↔ industrial con valor agregado (−)",
                 "Dim 2" = "potencia petrolera: crudo y refinados (+)",
                 "Dim 3" = "autosuficiencia alimentaria (+)")

ctb <- as.data.table(afm$group$contrib[, 1:3], keep.rownames = "bloque")
ctb <- melt(ctb, id.vars = "bloque", variable.name = "dim", value.name = "contrib")
ctb[, dim := factor(dim, labels = paste0("Dim ", 1:3, " (", sprintf("%.1f", eig_afm$pct[1:3]), " %)"))]
g <- ggplot(ctb, aes(contrib, reorder(bloque, contrib), fill = bloque)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.0f %%", contrib)), hjust = -0.15, size = 3.3) +
  geom_vline(xintercept = 100 / length(bloques), linetype = "dashed") +
  facet_wrap(~dim) +
  scale_fill_manual(values = colores_bloque, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "AFM: cuánto aporta cada bloque a cada eje",
       subtitle = paste0("Dim 1: ", lectura_afm[1], "\nDim 2: ", lectura_afm[2], " · Dim 3: ", lectura_afm[3],
                         "\nLínea punteada: aporte si todos los bloques pesaran igual (100/6)."),
       x = "Contribución del bloque (%)", y = NULL,
       caption = sprintf("Análisis factorial múltiple: cada bloque se pondera por 1/primer valor propio. %d ejes con valor propio > 1 (%.1f %% de la inercia).",
                         m_afm, eig_afm$pct_acum[m_afm])) +
  theme_minimal(base_size = 11)
ggsave(file.path(dir_fig, "06_5_afm_bloques.png"), g, width = 13, height = 6, dpi = 200, bg = "white")

circulo_afm <- function(ejes) {
  fviz_mfa_var(afm, "quanti.var", axes = ejes, palette = unname(colores_bloque[bloques]),
               repel = TRUE, labelsize = 3, geom = c("arrow", "text")) +
    labs(title = paste0("AFM · variables en Dim ", ejes[1], " y Dim ", ejes[2]),
         subtitle = paste0("Dim ", ejes[1], ": ", lectura_afm[ejes[1]], "\nDim ", ejes[2], ": ", lectura_afm[ejes[2]]),
         x = sprintf("Dim %d (%.1f %%)", ejes[1], eig_afm$pct[ejes[1]]),
         y = sprintf("Dim %d (%.1f %%)", ejes[2], eig_afm$pct[ejes[2]]), colour = "Bloque") +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom") + guides(colour = guide_legend(nrow = 2))
}
ggsave(file.path(dir_fig, "06_6_afm_variables_dim1_dim2.png"), circulo_afm(c(1, 2)), width = 10, height = 10, dpi = 200, bg = "white")
ggsave(file.path(dir_fig, "06_7_afm_variables_dim1_dim3.png"), circulo_afm(c(1, 3)), width = 10, height = 10, dpi = 200, bg = "white")

coords_afm <- cbind(panel[, .(iso3, nombre, anio, trienio, continente, sin_litoral)], as.data.table(afm$ind$coord[, 1:m_afm]))
setnames(coords_afm, paste0("Dim.", 1:m_afm), paste0("D", 1:m_afm))
saveRDS(list(afm = afm, eig = eig_afm, m_ret = m_afm, coords = coords_afm, lectura = lectura_afm, metodo = "AFM"),
        file.path(dir_proc, "afm.rds"))
