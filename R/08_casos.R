source("R/_comun.R")
library(ggplot2)
library(ggrepel)
library(patchwork)

C <- readRDS(file.path(dir_proc, "clusters.rds")); panel <- C$panel; pal <- C$pal
P <- readRDS(file.path(dir_proc, "afm.rds")); coords <- P$coords; dims <- paste0("D", 1:P$m_ret)
sectores <- readRDS(file.path(dir_proc, "baci_sectores_bilateral_iso.rds"))
paises <- fread(file.path(dir_proc, "paises_equivalencias.csv"))
nom <- setNames(paises$nombre, paises$iso3)

grupo_tri <- panel[trienio == "2021-23", .(grupo = names(which.max(table(grupo)))), by = iso3]
grupo_tri[, grupo := factor(grupo, levels = C$niveles)]

tri <- coords[trienio == "2021-23", lapply(.SD, mean), by = .(iso3, nombre), .SDcols = dims]
b <- as.numeric(tri[iso3 == "BOL", ..dims])
tri[, distancia := sqrt(rowSums(sweep(as.matrix(.SD), 2, b)^2)), .SDcols = dims]
vec <- merge(tri[iso3 != "BOL"][order(distancia)][1:12], grupo_tri, by = "iso3")
g <- ggplot(vec, aes(distancia, reorder(nombre, -distancia), fill = grupo)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", distancia)), hjust = -0.15, size = 3.3) +
  scale_fill_manual(values = pal) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Los 12 países con el perfil más parecido al de Bolivia, 2021-23",
       subtitle = sprintf("Distancia euclidiana en los %d ejes retenidos del AFM. Bolivia pertenece a: %s",
                          P$m_ret, grupo_tri[iso3 == "BOL"]$grupo),
       x = "Distancia a Bolivia (menor = más parecido)", y = NULL, fill = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom") + guides(fill = guide_legend(nrow = 2))
ggsave(file.path(dir_fig, "08_1_bolivia_pares.png"), g, width = 11, height = 7, dpi = 200, bg = "white")

casos <- c(BOL = "#000000", MNG = "#D81B60", RUS = "#1E88E5", KAZ = "#FFC107", PRY = "#004D40")
tr <- coords[iso3 %in% names(casos)][order(iso3, anio)]
fondo <- merge(tri, grupo_tri, by = "iso3")
g <- ggplot() +
  geom_hline(yintercept = 0, colour = "grey85") + geom_vline(xintercept = 0, colour = "grey85") +
  geom_point(data = fondo, aes(D1, D2, colour = grupo), alpha = 0.35, size = 1.8) +
  scale_colour_manual(values = pal, name = "Grupo (2021-23)")
g <- g +
  geom_path(data = tr, aes(D1, D2, group = iso3), colour = casos[tr$iso3], linewidth = 0.9,
            arrow = arrow(length = unit(0.18, "cm"), type = "closed")) +
  geom_point(data = tr[anio %in% c(2012, 2023)], aes(D1, D2), colour = casos[tr[anio %in% c(2012, 2023)]$iso3], size = 2.4) +
  geom_label_repel(data = tr[anio %in% c(2012, 2023)], aes(D1, D2, label = paste(nombre, anio)),
                   size = 3, colour = casos[tr[anio %in% c(2012, 2023)]$iso3], label.size = 0.2, max.overlaps = 30) +
  labs(title = "Trayectorias 2012-2023 en el plano del AFM",
       subtitle = paste0("Bolivia, Mongolia, Rusia, Kazajistán y Paraguay (media móvil de 3 años). Flecha: dirección del cambio.\n",
                         "Eje X: ", P$lectura[1], "\nEje Y: ", P$lectura[2]),
       x = sprintf("Dim 1 (%.1f %%)", P$eig$pct[1]), y = sprintf("Dim 2 (%.1f %%)", P$eig$pct[2]),
       caption = "Rusia dejó de publicar estadísticas de comercio en 2022: desde ese año sus flujos en BACI vienen de lo que declaran sus socios.") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom") + guides(colour = guide_legend(nrow = 2))
ggsave(file.path(dir_fig, "08_2_trayectorias.png"), g, width = 12, height = 9.5, dpi = 200, bg = "white")

ai <- panel[trienio == "2021-23", .(alim = mean(alim_total_kcal), fert = mean(ins_fertilizantes),
                                     ener = mean(ener_total), refi = mean(cad_refinado),
                                     bajo_fert = mean(bajo_ins_fertilizantes) > 0.5, bajo_refi = mean(bajo_cad_refinado) > 0.5),
            by = .(iso3, nombre)]
ai <- merge(ai, grupo_tri, by = "iso3")
ai <- merge(ai, C$dicc[, .(iso3, num, rol)], by = "iso3")
cuadrante <- function(d, x, y, et) {
  d[, cuad := fcase(get(x) >= 0 & get(y) >= 0, et[1], get(x) >= 0 & get(y) < 0, et[2],
                    get(x) < 0 & get(y) >= 0, et[3], default = et[4])]
  d
}
eje_ssr <- scale_x_continuous(breaks = c(-0.6, -0.33, 0, 0.33),
                              labels = function(b) sprintf("%.2f\n(SSR %.0f %%)", b, ssr_desde_balance(b)))
panel_ai <- function(d, x, y, et, titulo, xl, yl, bajo, n_lab = 10) {
  d[, chico := get(bajo)]
  d <- cuadrante(copy(d), x, y, et)
  cnt <- d[, .N, by = cuad]
  pos <- data.table(cuad = et, px = c(Inf, Inf, -Inf, -Inf), py = c(Inf, -Inf, Inf, -Inf),
                    hj = c(1.02, 1.02, -0.02, -0.02), vj = c(1.1, -0.1, 1.1, -0.1))
  pos <- merge(pos, cnt, by = "cuad")
  lab <- rbind(d[rol != "genérico"], d[cuad == et[2] & !chico][order(-get(x))][1:n_lab])
  ggplot(d, aes(.data[[x]], .data[[y]])) +
    annotate("rect", xmin = 0, xmax = Inf, ymin = -Inf, ymax = 0, fill = "#FFF3C4", alpha = 0.6) +
    geom_hline(yintercept = 0) + geom_vline(xintercept = 0) +
    geom_point(data = d[(chico)], shape = 21, size = 4.4, fill = "white", colour = "grey55", stroke = 0.6) +
    geom_text(data = d[(chico)], aes(label = num), size = 1.7, colour = "grey45") +
    geom_point(data = d[!(chico)], aes(fill = grupo, shape = rol), size = 4.6, colour = "grey20", stroke = 0.3, alpha = 0.9) +
    geom_text(data = d[!(chico)], aes(label = num), size = 1.7, colour = "white", fontface = "bold") +
    geom_label_repel(data = unique(lab, by = "iso3"), aes(label = paste(num, nombre), fontface = ifelse(rol == "especial", "bold", "plain")),
                     size = 2.7, max.overlaps = 40, label.size = 0.1, box.padding = 0.5) +
    scale_shape_manual(values = c(especial = 22, `típico` = 23, `genérico` = 21), guide = "none") +
    scale_fill_manual(values = pal) +
    guides(fill = guide_legend(nrow = 2, override.aes = list(shape = 21, size = 4))) +
    geom_label(data = pos, aes(px, py, label = paste0(cuad, "\n", N, " países"), hjust = hj, vjust = vj),
               inherit.aes = FALSE, size = 3, linewidth = 0, fill = alpha("white", 0.85), fontface = "bold") +
    eje_ssr +
    labs(title = titulo, x = xl, y = yl, fill = NULL,
         caption = "Número = país en el diccionario (anexo). Círculo blanco con borde gris: flujo chico en el eje Y (menos del 0,1 % de su comercio); su saldo se fijó en 0.") +
    theme_minimal(base_size = 10) + theme(legend.position = "bottom")
}
g1 <- panel_ai(ai, "alim", "fert",
               c("Autosuficiente e independiente", "Autosuficiente, pero importa sus fertilizantes",
                 "No autosuficiente, exporta fertilizantes", "Dependiente en ambos"),
               "Alimentos: producto frente a insumo", "Autosuficiencia alimentaria (balance ponderado por kcal)",
               "Saldo de fertilizantes (−1 importa todo, +1 exporta todo)", "bajo_fert")
g2 <- panel_ai(ai, "ener", "refi",
               c("Produce su energía y exporta refinados", "Produce su energía, pero importa refinados",
                 "Importa energía, exporta refinados", "Dependiente en ambos"),
               "Energía: fuente primaria frente a combustible refinado", "Autosuficiencia energética total (balance producción-consumo)",
               "Saldo de combustibles refinados (HS 2710)", "bajo_refi")
g <- (g1 / g2) + plot_layout(guides = "collect") & theme(legend.position = "bottom")
g <- g + plot_annotation(title = "Autosuficiencia no es independencia, 2021-23",
                         subtitle = "Zona amarilla: países que producen lo que consumen pero dependen del exterior para el insumo o el producto procesado.\nEn el eje X, entre paréntesis, la tasa de autosuficiencia (SSR) equivalente.")
ggsave(file.path(dir_fig, "08_3_autosuficiencia_vs_independencia.png"), g, width = 13, height = 17, dpi = 200, bg = "white")
fwrite(cuadrante(copy(ai), "alim", "fert", c("A", "B", "C", "D")), file.path(dir_proc, "autosuficiencia_independencia.csv"))

socios <- function(pais, flujo) {
  d <- if (flujo == "Exportaciones a") sectores[exp == pais & t %between% c(2021, 2023), .(socio = imp, v)]
       else sectores[imp == pais & t %between% c(2021, 2023), .(socio = exp, v)]
  d <- d[, .(v = sum(v)), by = socio][, w := v / sum(v)][order(-w)]
  hhi <- sum(d$w^2)
  d[, socio := fifelse(seq_len(.N) <= 5, nom[socio], "Resto")]
  d <- d[, .(w = sum(w)), by = socio]
  d[, `:=`(pais = nom[pais], hhi = hhi, flujo = flujo)]
}
sm <- rbindlist(lapply(c("BOL", "MNG"), function(p) rbind(socios(p, "Exportaciones a"), socios(p, "Importaciones desde"))))
sm[, socio := factor(socio, levels = unique(c(setdiff(sm[order(-w)]$socio, "Resto"), "Resto")))]
g <- ggplot(sm, aes(w, pais, fill = socio)) +
  geom_col(position = position_stack(reverse = TRUE), colour = "white", width = 0.6) +
  geom_text(aes(label = ifelse(w > 0.06, paste0(socio, "\n", round(100 * w), " %"), "")),
            position = position_stack(vjust = 0.5, reverse = TRUE), size = 2.8, colour = "white", lineheight = 0.85) +
  geom_text(data = unique(sm[, .(pais, flujo, hhi)]), aes(x = 1.01, y = pais, label = sprintf("HHI = %.2f", hhi)),
            inherit.aes = FALSE, hjust = 0, size = 3.4, fontface = "bold") +
  facet_wrap(~flujo, ncol = 1) +
  coord_cartesian(xlim = c(0, 1.12), clip = "off") +
  scale_x_continuous(labels = scales::percent, breaks = seq(0, 1, 0.25)) +
  scale_fill_manual(values = c(setNames(scales::hue_pal(l = 45)(nlevels(sm$socio) - 1), setdiff(levels(sm$socio), "Resto")), Resto = "grey60"),
                    guide = "none") +
  labs(title = "Mongolia y Bolivia: ¿cuánto dependen de pocos socios?, 2021-23",
       subtitle = "Comercio en alimentos, energía, minería y fertilizantes. HHI: 1 = un solo socio; < 0.15 = diversificado.\nMongolia, sin litoral y entre China y Rusia, frente a Bolivia, sin litoral y con cinco vecinos.",
       x = "Participación en el valor comerciado", y = NULL) +
  theme_minimal(base_size = 11)
ggsave(file.path(dir_fig, "08_4_mongolia_bolivia_socios.png"), g, width = 12, height = 7, dpi = 200, bg = "white")

ue27 <- c("AUT", "BEL", "BGR", "HRV", "CYP", "CZE", "DNK", "EST", "FIN", "FRA", "DEU", "GRC", "HUN", "IRL", "ITA",
          "LVA", "LTU", "LUX", "MLT", "NLD", "POL", "PRT", "ROU", "SVK", "SVN", "ESP", "SWE")
ru <- sectores[exp == "RUS", .(v = sum(v)), by = .(t, imp)]
ru[, destino := fcase(imp %in% ue27, "Unión Europea (27)", imp == "CHN", "China", imp == "IND", "India",
                      imp == "TUR", "Turquía", default = "Resto")]
ru <- ru[, .(v = sum(v)), by = .(t, destino)][, w := v / sum(v), by = t]
g <- ggplot(ru, aes(t, w, colour = destino)) +
  annotate("rect", xmin = 2022, xmax = 2023.4, ymin = -Inf, ymax = Inf, fill = "grey90") +
  geom_vline(xintercept = c(2014, 2022), linetype = "dashed") +
  annotate("text", x = 2014.1, y = 0.68, label = "2014: Crimea,\nprimeras sanciones", hjust = 0, size = 3) +
  annotate("text", x = 2022.1, y = 0.68, label = "2022: invasión de Ucrania;\ndatos espejo", hjust = 0, size = 3) +
  geom_line(linewidth = 1.1) + geom_point() +
  geom_text_repel(data = ru[t == max(t)], aes(label = destino), hjust = 0, nudge_x = 0.4, size = 3.2, direction = "y") +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(breaks = 2012:2023, limits = c(2012, 2025)) +
  labs(title = "Rusia: destino de sus exportaciones de alimentos, energía, minería y fertilizantes",
       subtitle = "Participación de cada destino en el valor exportado. Descriptivo: no atribuye causas.",
       x = NULL, y = NULL, colour = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "none")
ggsave(file.path(dir_fig, "08_5_rusia_destinos.png"), g, width = 11, height = 6.5, dpi = 200, bg = "white")

saveRDS(list(vecinos = vec, autosuf_indep = ai, socios = sm, rusia = ru), file.path(dir_proc, "casos.rds"))
