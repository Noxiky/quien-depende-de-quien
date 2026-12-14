source("R/_comun.R")
library(cluster)
library(factoextra)
library(fpc)
library(mclust)
library(ggplot2)
library(ggrepel)
library(ggalluvial)
library(patchwork)
options(factoextra.warn_hopkins = FALSE)

L <- readRDS(file.path(dir_proc, "panel.rds")); panel <- L$panel; activas <- L$activas
P <- readRDS(file.path(dir_proc, "afm.rds")); coords <- P$coords; m_ret <- P$m_ret
P_pca <- readRDS(file.path(dir_proc, "pca.rds"))
D <- readRDS(file.path(dir_proc, "diccionario.rds"))
dims <- paste0("D", 1:m_ret)
Z <- as.matrix(coords[, ..dims])

set.seed(2026)
med_tri <- coords[trienio != "intermedio", lapply(.SD, mean), by = .(iso3, trienio), .SDcols = dims]
hop <- get_clust_tendency(as.matrix(med_tri[, ..dims]), n = 150, graph = FALSE)$hopkins_stat
hop_anual <- rbindlist(lapply(anios, function(a) {
  set.seed(2026)
  z <- Z[panel$anio == a, , drop = FALSE]
  data.table(anio = a, H = get_clust_tendency(z, n = floor(0.3 * nrow(z)), graph = FALSE)$hopkins_stat)
}))
set.seed(2026)
z <- Z[panel$anio == 2020, ]
unif <- apply(z, 2, function(c) runif(length(c), min(c), max(c)))
hop_ctrl <- get_clust_tendency(unif, n = floor(0.3 * nrow(z)), graph = FALSE)$hopkins_stat

dZ <- dist(Z)
hw <- hclust(dZ, method = "ward.D2")
sil <- rbindlist(lapply(2:8, function(k) {
  set.seed(2026)
  pm <- pam(Z, k)
  km <- kmeans(Z, k, nstart = 25)
  data.table(K = k,
             PAM = pm$silinfo$avg.width,
             Ward = mean(silhouette(cutree(hw, k), dZ)[, 3]),
             `k-means` = mean(silhouette(km$cluster, dZ)[, 3]),
             ARI_PAM_Ward = adjustedRandIndex(pm$clustering, cutree(hw, k)))
}))

estab <- rbindlist(lapply(3:7, function(k) {
  set.seed(2026)
  cb <- clusterboot(Z, B = 20, clustermethod = claraCBI, k = k, count = FALSE, showplots = FALSE)
  data.table(K = k, jaccard = mean(cb$bootmean), jaccard_min = min(cb$bootmean))
}))

sel <- merge(sil, estab, by = "K")
k_final <- sel[jaccard_min >= 0.8][which.max(PAM)]$K
if (length(k_final) == 0) k_final <- sel[which.max(PAM)]$K

ks <- melt(sil[, .(K, PAM, Ward, `k-means`)], id.vars = "K", variable.name = "método", value.name = "silueta")
g1 <- ggplot(ks, aes(K, silueta, colour = método)) +
  annotate("rect", xmin = k_final - 0.4, xmax = k_final + 0.4, ymin = -Inf, ymax = Inf, fill = "#FFF3C4") +
  geom_line(linewidth = 0.9) + geom_point(size = 2.5) +
  annotate("text", x = k_final, y = max(ks$silueta) * 1.04, label = paste0("K elegido = ", k_final), fontface = "bold") +
  scale_colour_manual(values = c(PAM = "#1565C0", Ward = "#2E7D32", `k-means` = "#9E9E9E")) +
  labs(title = "Silueta promedio según el número de grupos", y = "Silueta promedio", x = "K", colour = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
g2 <- ggplot(estab, aes(K, jaccard)) +
  geom_hline(yintercept = 0.8, linetype = "dashed", colour = "#C62828") +
  annotate("label", x = 2.55, y = 0.93, label = "línea roja: el grupo menos estable debe superar 0.8", hjust = 0, size = 3.3, colour = "#C62828", linewidth = 0) +
  geom_col(aes(fill = K == k_final), width = 0.6) +
  geom_errorbar(aes(ymin = jaccard_min, ymax = jaccard), width = 0.2) +
  scale_fill_manual(values = c(`TRUE` = "#1565C0", `FALSE` = "grey70"), guide = "none") +
  labs(title = "Estabilidad bootstrap (PAM/CLARA, 20 remuestreos)", y = "Jaccard medio (barra = grupo menos estable)", x = "K") +
  theme_minimal(base_size = 12)
g <- g1 + g2 + plot_annotation(
  title = "Elección del número de grupos",
  subtitle = sprintf("Hopkins por año: %.2f a %.2f (datos uniformes de control: %.2f). Se elige el K con mayor silueta PAM entre los que tienen todos sus grupos estables.", min(hop_anual$H), max(hop_anual$H), hop_ctrl),
  caption = sprintf("Agrupamiento sobre los %d ejes retenidos del AFM; %d país-año. Estabilidad con CLARA, la versión de PAM para bases grandes.", m_ret, nrow(Z)))
ggsave(file.path(dir_fig, "07_1_eleccion_k.png"), g, width = 14, height = 6, dpi = 200, bg = "white")

set.seed(2026)
pm <- pam(Z, k_final)
panel[, cl_num := pm$clustering]
panel[, cl_ward := cutree(hw, k_final)]
set.seed(2026)
panel[, cl_km := kmeans(Z, k_final, nstart = 25)$cluster]

perfil <- panel[, lapply(.SD, mean), by = cl_num, .SDcols = activas]
nombra <- function(pf) {
  nm <- setNames(rep(NA_character_, nrow(pf)), pf$cl_num)
  r <- pf[ener_petroleo > 0.4 & ins_fertilizantes > 0.2]
  if (nrow(r)) nm[as.character(r[which.max(ener_petroleo)]$cl_num)] <- "Petroestados con déficit alimentario"
  r <- pf[is.na(nm[as.character(cl_num)])][which.max(min_elaborado)]
  nm[as.character(r$cl_num)] <- "Industrializados que importan materias primas"
  r <- pf[is.na(nm[as.character(cl_num)]) & cad_crudo > 0.5]
  if (nrow(r)) nm[as.character(r[which.max(cad_crudo)]$cl_num)] <- "Exportadores de energía y minerales"
  r <- pf[is.na(nm[as.character(cl_num)]) & exp_primario > 0.3 & ener_petroleo < 0 & cad_refinado < -0.5]
  if (nrow(r)) nm[as.character(r[which.max(exp_primario)]$cl_num)] <- "Exportadores primarios que importan energía e insumos"
  r <- pf[is.na(nm[as.character(cl_num)])][which.min(alim_cereales)]
  if (nrow(r)) nm[as.character(r$cl_num)] <- "Pequeños dependientes en casi todo"
  r <- pf[is.na(nm[as.character(cl_num)])]
  if (nrow(r)) nm[as.character(r$cl_num)] <- if (nrow(r) == 1) "Agro-mineros importadores de energía" else paste("Grupo", r$cl_num)
  nm
}
nombres <- nombra(perfil)

autos_vars <- activas[grepl("^alim_|^ener_", activas)]
perfil[, indice_autosuf := rowMeans(.SD), .SDcols = autos_vars]
orden <- perfil[order(-indice_autosuf)]$cl_num
niveles_cl <- unname(nombres[as.character(orden)])
panel[, grupo := factor(nombres[as.character(cl_num)], levels = niveles_cl)]
pal <- setNames(c("#1565C0", "#2E7D32", "#EF6C00", "#7B1FA2", "#C62828", "#6D4C41", "#00838F", "#AD1457")[seq_along(niveles_cl)], niveles_cl)

rob <- data.table(
  comparacion = c("PAM vs Ward", "PAM vs k-means", "AFM vs Gower con pesos por bloque (21 variables originales)",
                  "Con todos los países vs sin países de menos de 1 millón", "AFM (bloques con igual peso) vs PCA simple"),
  ARI = NA_real_)
rob$ARI[1] <- adjustedRandIndex(panel$cl_num, panel$cl_ward)
rob$ARI[2] <- adjustedRandIndex(panel$cl_num, panel$cl_km)
set.seed(2026)
pg <- pam(daisy(as.data.frame(panel[, ..activas]), metric = "gower",
                weights = as.numeric(1 / table(D$bloque[activas])[D$bloque[activas]])), k_final, diss = TRUE)
rob$ARI[3] <- adjustedRandIndex(panel$cl_num, pg$clustering)
grandes <- which(panel$poblacion >= 1e6)
set.seed(2026)
rob$ARI[4] <- adjustedRandIndex(panel$cl_num[grandes], pam(Z[grandes, ], k_final)$clustering)
set.seed(2026)
rob$ARI[5] <- adjustedRandIndex(panel$cl_num, pam(as.matrix(P_pca$coords[, paste0("D", 1:P_pca$m_ret), with = FALSE]), k_final)$clustering)

set.seed(2026)
iso_p <- panel$iso3
paises_b <- unique(iso_p)
jac_pais <- t(replicate(100, {
  sp <- sample(paises_b, replace = TRUE)
  idx <- unlist(lapply(sp, function(p) which(iso_p == p)))
  pb <- clara(Z[idx, ], k_final, samples = 20)$clustering
  sapply(seq_len(k_final), function(k) {
    a <- panel$cl_num[idx] == k
    max(sapply(seq_len(k_final), function(j) sum(a & pb == j) / sum(a | pb == j)))
  })
}))
corte <- coords[trienio == "2021-23", lapply(.SD, mean), by = iso3, .SDcols = dims]
corte <- merge(corte, panel[trienio == "2021-23", .(g = as.integer(names(which.max(table(cl_num))))), by = iso3], by = "iso3")
set.seed(2026)
pm_corte <- pam(as.matrix(corte[, ..dims]), k_final)
rob <- rbind(rob, data.table(comparacion = "Panel país-año vs un punto por país (2021-23)", ARI = adjustedRandIndex(corte$g, pm_corte$clustering)))

cohesion <- function(Z, cl) {
  tss <- sum(scale(Z, scale = FALSE)^2)
  wss <- sum(sapply(split(as.data.frame(Z), cl), function(d) sum(scale(d, scale = FALSE)^2)))
  1 - wss / tss
}
calidad <- data.table(
  indicador = c("Silueta promedio (PAM)", "R2 = BSS / TSS", "Jaccard bootstrap medio", "Jaccard del grupo menos estable",
                "Correlación cofenética (Ward)", "Hopkins por año (mín-máx)", "Hopkins con datos uniformes (control)",
                "Jaccard bootstrap por país (100 remuestreos)", "Jaccard por país del grupo menos estable", "Silueta con un punto por país (2021-23)"),
  valor = c(sprintf("%.3f", pm$silinfo$avg.width), sprintf("%.3f", cohesion(Z, panel$cl_num)),
            sprintf("%.2f", sel[K == k_final]$jaccard), sprintf("%.2f", sel[K == k_final]$jaccard_min),
            sprintf("%.3f", cor(dZ, cophenetic(hw))),
            sprintf("%.2f-%.2f", min(hop_anual$H), max(hop_anual$H)), sprintf("%.2f", hop_ctrl),
            sprintf("%.2f", mean(jac_pais)), sprintf("%.2f", min(colMeans(jac_pais))), sprintf("%.3f", pm_corte$silinfo$avg.width)))
fwrite(calidad, file.path(dir_proc, "calidad_agrupamiento.csv"))
fwrite(rob, file.path(dir_proc, "robustez_ari.csv"))
fwrite(sel, file.path(dir_proc, "eleccion_k.csv"))

tri <- panel[trienio == "2021-23"]
tri_c <- coords[trienio == "2021-23", lapply(.SD, mean), by = .(iso3, nombre), .SDcols = dims]
tri_c <- merge(tri_c, tri[, .(grupo = names(which.max(table(grupo)))), by = iso3], by = "iso3")
tri_c[, grupo := factor(grupo, levels = niveles_cl)]
tipicos <- tri_c[, {
  m <- as.matrix(.SD); d <- as.matrix(dist(m))
  .(iso3 = iso3[which.min(rowSums(d))])
}, by = grupo, .SDcols = dims]
tri_c[, rol := fcase(iso3 %in% paises_especiales, "especial", iso3 %in% tipicos$iso3, "típico", default = "genérico")]
tri_c[, num := frank(nombre, ties.method = "first")]
dicc <- tri_c[order(num), .(num, iso3, pais = nombre, grupo, rol)]
fwrite(dicc, file.path(dir_proc, "diccionario_paises.csv"))
lect <- P$lectura

plano <- function(ex, ey, archivo, nota_sup, nota_inf) {
  ax <- paste0("D", ex); ay <- paste0("D", ey)
  g <- ggplot(tri_c, aes(.data[[ax]], .data[[ay]], colour = grupo)) +
    geom_hline(yintercept = 0, colour = "grey80") + geom_vline(xintercept = 0, colour = "grey80") +
    stat_ellipse(aes(fill = grupo), geom = "polygon", alpha = 0.08, level = 0.8, show.legend = FALSE) +
    geom_point(data = coords, aes(.data[[ax]], .data[[ay]]), colour = "grey88", size = 0.6, inherit.aes = FALSE) +
    geom_point(aes(fill = grupo, size = rol, shape = rol), colour = "grey20", stroke = 0.3, alpha = 0.9) +
    geom_text(aes(label = num), size = 1.9, colour = "white", fontface = "bold") +
    geom_label_repel(data = tri_c[rol != "genérico"], aes(label = paste0(num, " ", nombre, ifelse(rol == "típico", " (típico)", "")),
                                                          fontface = ifelse(rol == "especial", "bold", "plain")),
                     size = 3, max.overlaps = 40, show.legend = FALSE, label.size = 0.15, min.segment.length = 0, box.padding = 0.6) +
    scale_size_manual(values = c(especial = 6.5, `típico` = 6.5, `genérico` = 4.6), name = NULL) +
    scale_shape_manual(values = c(especial = 22, `típico` = 23, `genérico` = 21), name = NULL) +
    scale_colour_manual(values = pal) + scale_fill_manual(values = pal) +
    annotate("label", x = max(tri_c[[ax]]), y = max(tri_c[[ay]]), hjust = 1, vjust = 1, size = 3, linewidth = 0, fill = "#F5F5F5", label = nota_sup) +
    annotate("label", x = min(tri_c[[ax]]), y = min(tri_c[[ay]]), hjust = 0, vjust = 0, size = 3, linewidth = 0, fill = "#F5F5F5", label = nota_inf) +
    labs(title = "Tipos de países según su autosuficiencia y dependencia, 2021-23",
         subtitle = paste0("Eje X: ", lect[ex], "\nEje Y: ", lect[ey]),
         x = sprintf("Dim %d (%.1f %%)", ex, P$eig$pct[ex]), y = sprintf("Dim %d (%.1f %%)", ey, P$eig$pct[ey]), colour = NULL,
         caption = "Cada círculo es un país (promedio 2021-23); el número dentro lo identifica en el diccionario de países (anexo). Puntos grises: todos los país-año 2012-2023.\nCuadrado: caso especial (Bolivia, Mongolia, Rusia). Rombo: país típico del grupo (medoide). Elipses: 80 % de cada grupo. Ejes del AFM (bloques con igual peso).") +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom") +
    guides(colour = "none", fill = guide_legend(nrow = 2, override.aes = list(size = 5, shape = 21)))
  ggsave(file.path(dir_fig, archivo), g, width = 15, height = 12.5, dpi = 200, bg = "white")
}
plano(1, 2, "07_2_grupos_plano_dim1_dim2.png",
      "Arriba a la derecha: exporta materias primas\ny produce petróleo", "Abajo a la izquierda: industrial\nque importa petróleo")
plano(1, 3, "07_2b_grupos_plano_dim1_dim3.png",
      "Arriba a la derecha: exporta materias primas\ny produce sus alimentos", "Abajo a la izquierda: industrial\nque importa alimentos")

sil_cl <- data.table(grupo = factor(nombres[as.character(pm$silinfo$widths[, 1])], levels = niveles_cl),
                     s = pm$silinfo$widths[, 3])
sil_g <- sil_cl[, .(s = mean(s), negativos = mean(s < 0), n = .N), by = grupo]
g <- ggplot(sil_g, aes(s, reorder(grupo, s), fill = grupo)) +
  annotate("rect", xmin = 0.26, xmax = 0.5, ymin = -Inf, ymax = Inf, fill = "grey95") +
  annotate("rect", xmin = 0.5, xmax = 0.7, ymin = -Inf, ymax = Inf, fill = "#E8F5E9") +
  annotate("text", x = c(0.38, 0.6), y = Inf, vjust = 1.5, size = 3.2,
           label = c("0.26-0.50: estructura débil", "0.51-0.70: razonable")) +
  geom_col(width = 0.6) +
  geom_vline(xintercept = pm$silinfo$avg.width, linetype = "dashed") +
  geom_text(aes(label = sprintf("%.2f · %d país-año · %.0f %% con s < 0", s, n, 100 * negativos)), hjust = -0.05, size = 3.2) +
  scale_fill_manual(values = pal, guide = "none") +
  scale_x_continuous(limits = c(0, 0.75)) +
  labs(title = "Silueta por grupo",
       subtitle = sprintf("Línea punteada: silueta promedio global = %.3f. Bandas de interpretación de Kaufman y Rousseeuw (1990).", pm$silinfo$avg.width),
       x = "Silueta promedio del grupo", y = NULL) +
  theme_minimal(base_size = 11)
ggsave(file.path(dir_fig, "07_1b_silueta_por_grupo.png"), g, width = 12, height = 5.5, dpi = 200, bg = "white")

perfil_l <- melt(panel[, lapply(.SD, median), by = grupo, .SDcols = activas], id.vars = "grupo")
perfil_l[, etiqueta := D$etiquetas[as.character(variable)]]
perfil_l[, bloque := D$bloque[as.character(variable)]]
perfil_l[, texto := fifelse(grepl("^alim_|^ener_", variable),
                            as.character(nivel_ssr(ssr_desde_balance(pmin(value, 0.999)))),
                            sprintf("%.2f", value))]
perfil_l[, bloque := factor(bloque, levels = names(D$colores_bloque))]
g <- ggplot(perfil_l, aes(grupo, etiqueta, fill = value)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = texto), size = 2.8) +
  facet_grid(bloque ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_fill_gradient2(low = "#C62828", mid = "white", high = "#1565C0", midpoint = 0, limits = c(-1, 1),
                       name = "Saldo o balance\n(−1 importa todo,\n+1 exporta todo)") +
  scale_x_discrete(labels = function(x) gsub(" ", "\n", x)) +
  labs(title = "Perfil de cada grupo (mediana de sus país-año)",
       subtitle = "Alimentos y energía: nivel de autosuficiencia (producción / consumo). Resto: valor del saldo o del índice.\nGrupos ordenados de izquierda a derecha por su índice de autosuficiencia promedio.",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 10) +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, face = "bold"), panel.grid = element_blank())
ggsave(file.path(dir_fig, "07_3_perfil_grupos.png"), g, width = 13, height = 10, dpi = 200, bg = "white")

rk <- panel[, .(indice = rowMeans(.SD)), by = .(grupo, iso3, anio), .SDcols = autos_vars]
rk_g <- rk[, .(media = mean(indice), q1 = quantile(indice, 0.25), q3 = quantile(indice, 0.75), n_paises = uniqueN(iso3)), by = grupo]
g <- ggplot(rk_g, aes(media, reorder(grupo, media), colour = grupo)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = q1, xmax = q3), width = 0.25, linewidth = 1, orientation = "y") +
  geom_point(size = 4) +
  geom_text(aes(label = paste0(n_paises, " países")), vjust = -1.2, size = 3.2, show.legend = FALSE) +
  annotate("text", x = 0.02, y = 0.55, label = "← importa más de lo que produce | produce más de lo que consume →", hjust = 0.5, size = 3.2) +
  scale_colour_manual(values = pal, guide = "none") +
  labs(title = "Ranking de grupos por autosuficiencia en alimentos y energía",
       subtitle = "Índice = promedio de los 12 balances producción-consumo (9 grupos de alimentos y 3 fuentes de energía). Barra: rango intercuartílico.",
       x = "Índice de autosuficiencia (0 = produce lo mismo que consume)", y = NULL) +
  theme_minimal(base_size = 12)
ggsave(file.path(dir_fig, "07_4_ranking_grupos.png"), g, width = 11, height = 6, dpi = 200, bg = "white")

mundo <- as.data.table(map_data("world"))
mundo[, iso3 := countrycode::countrycode(region, "country.name", "iso3c", warn = FALSE)]
mundo[region == "Taiwan", iso3 := "TWN"]
mundo <- merge(mundo, tri_c[, .(iso3, grupo)], by = "iso3", all.x = TRUE, sort = FALSE)
setorder(mundo, group, order)
g <- ggplot(mundo, aes(long, lat, group = group, fill = grupo)) +
  geom_polygon(colour = "white", linewidth = 0.08) +
  scale_fill_manual(values = pal, na.value = "grey85", na.translate = TRUE,
                    labels = function(x) ifelse(is.na(x), "sin datos (fuera de alguna base)", x)) +
  coord_quickmap(ylim = c(-56, 84)) +
  labs(title = "Tipos de países según autosuficiencia y dependencia, 2021-23", fill = NULL,
       caption = "Grupo más frecuente de cada país en 2021-2023. Gris: país sin datos en FAO, EIA o BACI (p. ej. Japón y Singapur no tienen hoja de balance FAO).") +
  theme_void(base_size = 11) + theme(legend.position = "bottom") + guides(fill = guide_legend(nrow = 2))
ggsave(file.path(dir_fig, "07_5_mapa_grupos.png"), g, width = 14, height = 7.5, dpi = 200, bg = "white")

moda <- panel[trienio != "intermedio", .(grupo = names(which.max(table(grupo)))), by = .(iso3, nombre, trienio)]
mov <- dcast(moda, iso3 + nombre ~ trienio, value.var = "grupo")
mov <- mov[complete.cases(mov)]
mov[, cambia := `2012-14` != `2017-19` | `2017-19` != `2021-23`]
fwrite(mov, file.path(dir_proc, "movimientos_trienios.csv"))
al <- melt(mov, id.vars = c("iso3", "nombre", "cambia"), variable.name = "trienio", value.name = "grupo")
al[, grupo := factor(grupo, levels = niveles_cl)]
al[, cambia := factor(fifelse(cambia, "cambia", "se mantiene"), levels = c("cambia", "se mantiene"))]
cambian <- mov[(cambia)]
g <- ggplot(al, aes(x = trienio, stratum = grupo, alluvium = iso3, fill = grupo)) +
  geom_flow(aes(alpha = cambia), width = 0.28) +
  geom_stratum(width = 0.28, colour = "white") +
  geom_text(stat = "stratum", aes(label = after_stat(count)), colour = "white", fontface = "bold", size = 3.5) +
  scale_alpha_manual(values = c(cambia = 0.95, `se mantiene` = 0.18), guide = "none") +
  scale_fill_manual(values = pal) +
  labs(title = sprintf("Movimientos entre grupos: %d de %d países cambian de tipo en algún trienio", nrow(cambian), nrow(mov)),
       subtitle = paste(strwrap(paste0("Flujos resaltados = países que cambian: ", paste(cambian$nombre, collapse = ", ")), 150), collapse = "\n"),
       x = NULL, y = "Número de países", fill = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom", plot.subtitle = element_text(size = 8.5)) +
  guides(fill = guide_legend(nrow = 2))
ggsave(file.path(dir_fig, "07_6_movimientos_grupos.png"), g, width = 12, height = 8, dpi = 200, bg = "white")

tr_m <- melt(cambian, id.vars = c("iso3", "nombre", "cambia"), variable.name = "trienio", value.name = "grupo")
tr_m[, grupo := factor(grupo, levels = niveles_cl)]
tr_m[, nombre := factor(nombre, levels = rev(cambian[order(`2012-14`, `2021-23`)]$nombre))]
g <- ggplot(tr_m, aes(trienio, nombre, fill = grupo)) +
  geom_tile(colour = "white", linewidth = 1) +
  scale_fill_manual(values = pal, drop = FALSE) +
  labs(title = "Los países que cambian de tipo y hacia dónde",
       subtitle = "Cada fila es un país; el color es su grupo más frecuente en el trienio.",
       x = NULL, y = NULL, fill = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom", panel.grid = element_blank()) +
  guides(fill = guide_legend(nrow = 2))
ggsave(file.path(dir_fig, "07_7_paises_que_cambian.png"), g, width = 10, height = 8, dpi = 200, bg = "white")

saveRDS(list(panel = panel, k_final = k_final, pal = pal, niveles = niveles_cl, perfil = perfil, nombres = nombres,
             hopkins = hop, hopkins_anual = hop_anual, hopkins_control = hop_ctrl, calidad = calidad, sel = sel, rob = rob, tri_c = tri_c, tipicos = tipicos, dicc = dicc, mov = mov, medoides = coords[pm$id.med, .(iso3, anio)]),
        file.path(dir_proc, "clusters.rds"))
