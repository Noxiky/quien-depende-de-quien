source("R/_comun.R")
library(ggplot2)
library(ggrepel)
library(cluster)
library(factoextra)

C <- readRDS(file.path(dir_proc, "clusters.rds")); panel <- C$panel; pal <- C$pal; k <- C$k_final
P <- readRDS(file.path(dir_proc, "afm.rds")); coords <- P$coords; dims <- paste0("D", 1:P$m_ret)
L <- readRDS(file.path(dir_proc, "panel.rds")); activas <- L$activas
D <- readRDS(file.path(dir_proc, "diccionario.rds"))
Z <- as.matrix(coords[, ..dims])
dZ <- dist(Z)

enlaces <- c(simple = "single", completo = "complete", promedio = "average", Ward = "ward.D2")
arboles <- lapply(enlaces, function(m) hclust(dZ, method = m))
di <- diana(dZ)
arboles$DIANA <- as.hclust(di)
sil_k <- rbindlist(lapply(names(arboles), function(m) {
  rbindlist(lapply(2:8, function(kk) {
    cl <- cutree(arboles[[m]], kk)
    data.table(metodo = m, K = kk, silueta = mean(silhouette(cl, dZ)[, 3]), negativos = mean(silhouette(cl, dZ)[, 3] < 0),
               grupo_min = min(table(cl)))
  }))
}))
set.seed(2026)
sil_pam <- rbindlist(lapply(2:8, function(kk) {
  pm <- pam(Z, kk)
  data.table(metodo = "PAM", K = kk, silueta = pm$silinfo$avg.width, negativos = mean(pm$silinfo$widths[, 3] < 0),
             grupo_min = min(table(pm$clustering)))
}))
sil_k <- rbind(sil_k, sil_pam)
tabla_enlaces <- sil_k[K == k][, `:=`(
  cofenetica = sapply(metodo, function(m) if (m == "PAM") NA_real_ else cor(dZ, cophenetic(arboles[[m]]))),
  coef_aglomerativo = sapply(metodo, function(m) if (m == "PAM") NA_real_ else if (m == "DIANA") di$dc else coef(arboles[[m]])))]
fwrite(tabla_enlaces, file.path(dir_proc, "tabla_enlaces.csv"))
fwrite(sil_k, file.path(dir_proc, "silueta_metodos_k.csv"))

g <- ggplot(sil_k, aes(K, silueta, colour = metodo)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0.26, ymax = 0.5, fill = "grey95") +
  annotate("text", x = 2, y = 0.49, label = "0,26-0,50: estructura débil (Kaufman y Rousseeuw)", hjust = 0, size = 3, colour = "grey40") +
  geom_vline(xintercept = k, linetype = "dashed") +
  geom_line(linewidth = 0.9) + geom_point(size = 2.2) +
  geom_text_repel(data = sil_k[K == 8], aes(label = metodo), nudge_x = 0.3, hjust = 0, size = 3.2, direction = "y") +
  scale_x_continuous(breaks = 2:8, limits = c(2, 8.8)) +
  scale_colour_manual(values = c(PAM = "#000000", Ward = "#1565C0", promedio = "#2E7D32", completo = "#EF6C00",
                                 DIANA = "#7B1FA2", simple = "#C62828"), guide = "none") +
  labs(title = "Silueta promedio por método y número de grupos",
       subtitle = sprintf("Línea punteada: K = %d elegido. PAM, Ward y promedio rondan 0,34-0,36; el enlace simple encadena y deja grupos de 1 país.", k),
       x = "K", y = "Silueta promedio") +
  theme_minimal(base_size = 11)
ggsave(file.path(dir_fig, "07_8_tabla_enlaces.png"), g, width = 11, height = 6, dpi = 200, bg = "white")

set.seed(2026)
km100 <- kmeans(Z, centers = 100, nstart = 10, iter.max = 50)
hc100 <- hclust(dist(km100$centers), method = "ward.D2", members = km100$size)
cen <- data.table(centro = seq_len(100), tam = km100$size)
cen[, grupo := sapply(centro, function(c) names(which.max(table(panel$grupo[km100$cluster == c]))))]
cen[, rep := sapply(centro, function(c) {
  idx <- which(km100$cluster == c)
  w <- table(panel$iso3[idx]); names(w)[which.max(w)]
})]
hc100$labels <- paste0(cen$rep, " (", cen$tam, ")")
g <- fviz_dend(hc100, k = k, cex = 0.45, horiz = TRUE, rect = TRUE, rect_fill = TRUE, show_labels = TRUE) +
  labs(title = "Dendrograma híbrido: Ward sobre 100 centros de k-means",
       subtitle = sprintf("Cada hoja resume varios país-año: país más frecuente y, entre paréntesis, cuántos país-año agrupa. Corte en K = %d.", k),
       y = "Altura (Ward)")
ggsave(file.path(dir_fig, "07_9_dendrograma_hibrido.png"), g, width = 10, height = 14, dpi = 200, bg = "white")
corte <- cutree(hc100, k)[km100$cluster]
acuerdo_hibrido <- mclust::adjustedRandIndex(corte, panel$cl_num)

A <- readRDS(file.path(dir_proc, "panel_ampliado.rds"))
A <- A[trienio == "2021-23", lapply(.SD, function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)),
       by = .(iso3, nombre), .SDcols = activas]
A <- A[!is.na(nombre)]
w <- as.numeric(1 / table(D$bloque[activas])[D$bloque[activas]])
dG <- as.matrix(daisy(as.data.frame(A[, ..activas]), metric = "gower", weights = w))
dimnames(dG) <- list(A$iso3, A$iso3)
completos <- intersect(A$iso3, C$dicc$iso3)
nuevos <- setdiff(A$iso3, completos)
grupo_ref <- setNames(as.character(C$dicc$grupo), C$dicc$iso3)
asigna <- rbindlist(lapply(nuevos, function(p) {
  d <- sort(dG[p, completos])[1:5]
  gr <- grupo_ref[names(d)]
  data.table(iso3 = p, pais = A[iso3 == p]$nombre,
             variables_con_dato = sum(!is.na(unlist(A[iso3 == p, ..activas]))),
             grupo = names(which.max(table(gr))), votos = max(table(gr)),
             vecinos = paste0(names(d), " ", sprintf("%.2f", d), collapse = ", "))
}))
asigna <- asigna[variables_con_dato >= 12]
fwrite(asigna, file.path(dir_proc, "gower_paises_sin_fao.csv"))

foco <- asigna[iso3 %in% c("JPN", "SGP")]
vec <- rbindlist(lapply(foco$iso3, function(p) {
  d <- sort(dG[p, completos])[1:8]
  data.table(pais = A[iso3 == p]$nombre, vecino = C$dicc[match(names(d), iso3)]$pais, d = d,
             grupo = factor(grupo_ref[names(d)], levels = C$niveles))
}))
g <- ggplot(vec, aes(d, reorder(paste(vecino), -d), fill = grupo)) +
  geom_col(width = 0.7) + geom_text(aes(label = sprintf("%.3f", d)), hjust = -0.15, size = 3.1) +
  facet_wrap(~pais, scales = "free_y") +
  scale_fill_manual(values = pal) + scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Japón y Singapur: los 8 países más parecidos según Gower, 2021-23",
       subtitle = "Sin balance alimentario de la FAO: Gower compara solo energía, minería, fertilizantes y concentración (delta = 0 en las variables que faltan).",
       x = "Distancia de Gower (0 = idénticos, 1 = opuestos)", y = NULL, fill = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom") + guides(fill = guide_legend(nrow = 2))
ggsave(file.path(dir_fig, "07_10_gower_japon_singapur.png"), g, width = 12, height = 6, dpi = 200, bg = "white")

banderas <- grep("^bajo_", names(panel), value = TRUE)
fl <- panel[trienio == "2021-23", lapply(.SD, function(x) mean(x) > 0.5), by = .(iso3), .SDcols = banderas]
fl <- merge(fl, C$dicc[, .(iso3, grupo)], by = "iso3")
fl_l <- melt(fl, id.vars = c("iso3", "grupo"), variable.name = "variable", value.name = "bajo")
resumen <- fl_l[, .(pct = 100 * mean(bajo), n = sum(bajo)), by = .(grupo, variable)]
resumen[, variable := sub("^bajo_", "", variable)]
resumen[, etiqueta := D$etiquetas[variable]]
resumen[is.na(etiqueta), etiqueta := variable]
pruebas <- fl_l[, .(p = suppressWarnings(chisq.test(table(grupo, bajo))$p.value)), by = variable]
pruebas[, variable := sub("^bajo_", "", variable)]
fwrite(merge(resumen, pruebas, by = "variable"), file.path(dir_proc, "flujos_chicos_por_grupo.csv"))
g <- ggplot(resumen, aes(grupo, etiqueta, fill = pct)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.0f %%\n(%d)", pct, n)), size = 3, lineheight = 0.85) +
  scale_fill_gradient(low = "#F7FBFF", high = "#08519C", name = "% de países\ncon flujo chico") +
  scale_x_discrete(labels = function(x) gsub(" ", "\n", x)) +
  labs(title = "Flujos chicos por grupo, 2021-23",
       subtitle = "Porcentaje (y número) de países del grupo en que la fuente o etapa pesa menos del umbral. Estas marcas no entran en la distancia:\nse usan para describir los grupos (variables suplementarias).",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 11) + theme(panel.grid = element_blank())
ggsave(file.path(dir_fig, "07_11_flujos_chicos.png"), g, width = 12, height = 6.5, dpi = 200, bg = "white")

dic <- copy(C$dicc)
dic[, grupo_corto := c("Exportadores de energía y minerales" = "Energía y minerales", "Agro-mineros importadores de energía" = "AMI",
                       "Industriales importadores de materias primas" = "IIM", "Industrializados que importan materias primas" = "Industrializados", "Pequeños dependientes en casi todo" = "PDT", "Exportadores primarios que importan energía e insumos" = "Primarios que importan energía",
                       "Petroestados con déficit alimentario" = "PDA")[as.character(grupo)]]
fwrite(dic, file.path(dir_proc, "diccionario_paises.csv"))

saveRDS(list(tabla_enlaces = tabla_enlaces, sil_k = sil_k, acuerdo_hibrido = acuerdo_hibrido, gower = asigna,
             flujos_chicos = merge(resumen, pruebas, by = "variable")), file.path(dir_proc, "extensiones.rds"))
