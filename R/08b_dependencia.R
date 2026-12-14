source("R/_comun.R")
library(ggplot2)
library(ggrepel)
library(jsonlite)

C <- readRDS(file.path(dir_proc, "clusters.rds")); pal <- C$pal; dicc <- C$dicc; panel <- C$panel
A <- readRDS(file.path(dir_proc, "afm.rds")); dims <- paste0("D", 1:A$m_ret)
sectores <- readRDS(file.path(dir_proc, "baci_sectores_bilateral_iso.rds"))
paises <- fread(file.path(dir_proc, "paises_equivalencias.csv"))
nom <- setNames(paises$nombre, paises$iso3)
nom_f <- function(x) fifelse(is.na(nom[x]), x, nom[x])
pan <- dicc$iso3
grp <- setNames(as.character(dicc$grupo), dicc$iso3)
sigla <- c("Exportadores de energía y minerales" = "Energía y minerales", "Exportadores primarios que importan energía e insumos" = "Primarios que importan energía",
           "Industrializados que importan materias primas" = "Industrializados")
nombres_sector <- c(alimentos = "Alimentos", energia = "Energía", mineria = "Minería", insumos = "Fertilizantes")

s3 <- sectores[t %between% c(2021, 2023) & exp != imp]
m <- s3[imp %in% pan, .(v = sum(v) / 3), by = .(imp, exp)]
m[, w := v / sum(v), by = imp]
x_dest <- s3[exp %in% pan, .(v = sum(v) / 3), by = .(exp, imp)]
x_dest[, w := v / sum(v), by = exp]

prov <- m[, .(v = sum(v), n10 = sum(w >= 0.10), n25 = sum(w >= 0.25)), by = exp]
prov[, sh := v / sum(v)]
top1 <- m[order(imp, -w)][, .SD[1], by = imp]
prov <- merge(prov, top1[, .(n_top = .N), by = exp], by = "exp", all.x = TRUE)
prov[is.na(n_top), n_top := 0]
setorder(prov, -sh)
prov[, `:=`(cum = cumsum(sh), rango = seq_len(.N), pais = nom_f(exp), grupo = grp[exp])]
n80 <- which(prov$cum >= 0.8)[1]

pp <- prov[1:30]
pp[, pais := factor(pais, levels = pais)]
pp[, color := fifelse(is.na(grupo), "Sin grupo (fuera del panel)", grupo)]
esc <- max(pp$sh) / 1
g <- ggplot(pp, aes(pais, sh)) +
  geom_col(aes(fill = color), width = 0.75) +
  geom_line(aes(y = cum * esc, group = 1), colour = "grey20", linewidth = 0.7) +
  geom_point(aes(y = cum * esc), colour = "grey20", size = 1.3) +
  geom_hline(yintercept = 0.8 * esc, linetype = "dashed", colour = "grey40") +
  geom_text(aes(label = n10), vjust = -0.4, size = 2.8, fontface = "bold") +
  scale_fill_manual(values = c(pal, `Sin grupo (fuera del panel)` = "grey60"), name = NULL) +
  scale_y_continuous(labels = scales::percent, name = "Participación en lo que importan los 173 países con datos en 2021-23",
                     sec.axis = sec_axis(~ . / esc, labels = scales::percent, name = "Acumulado (línea)")) +
  labs(title = "¿De quién depende el mundo? Los 30 mayores proveedores, 2021-23",
       subtitle = sprintf("Alimentos, energía, minería y fertilizantes, en dólares. %d de %d proveedores concentran el 80 %% de lo importado.\nNúmero sobre la barra: países que le compran al menos el 10 %% de sus importaciones.",
                          n80, nrow(prov)),
       x = NULL) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 55, hjust = 1), legend.position = "bottom") +
  guides(fill = guide_legend(nrow = 2))
ggsave(file.path(dir_fig, "08_6_pareto_proveedores.png"), g, width = 12, height = 7, dpi = 200, bg = "white")

ms <- s3[imp %in% pan, .(v = sum(v) / 3), by = .(sector, imp, exp)]
ms[, w := v / sum(v), by = .(sector, imp)]
ps <- ms[, .(v = sum(v), n10 = sum(w >= 0.10)), by = .(sector, exp)][, sh := v / sum(v), by = sector]
ps <- ps[order(sector, -sh)][, .SD[1:8], by = sector]
ps[, `:=`(sector = factor(nombres_sector[sector], levels = nombres_sector), pais = nom_f(exp), grupo = fifelse(is.na(grp[exp]), "Sin grupo (fuera del panel)", grp[exp]))]
ps[, eje := paste(pais, sector, sep = "___")]
g <- ggplot(ps, aes(sh, reorder(eje, sh), fill = grupo)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.0f %%  ·  %d países", 100 * sh, n10)), hjust = -0.05, size = 2.9) +
  facet_wrap(~sector, scales = "free_y", ncol = 2) +
  scale_y_discrete(labels = function(x) sub("___.*", "", x)) +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.6))) +
  scale_fill_manual(values = c(pal, `Sin grupo (fuera del panel)` = "grey60"), name = NULL) +
  labs(title = "Mayores proveedores por sector, 2021-23",
       subtitle = "Participación en lo que importan los 173 países con datos en 2021-23 · países que le compran al menos el 10 % de sus importaciones del sector",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom") + guides(fill = guide_legend(nrow = 2))
ggsave(file.path(dir_fig, "08_7_proveedores_por_sector.png"), g, width = 12, height = 7.5, dpi = 200, bg = "white")

top1[, prov_nom := nom_f(exp)]
lideres <- top1[, .N, by = .(exp, prov_nom)][order(-N)][1:8]
otro <- "Otro proveedor principal"
top1[, prov_mapa := factor(fifelse(prov_nom %in% lideres$prov_nom, prov_nom, otro), levels = c(lideres$prov_nom, otro))]
col_prov <- setNames(c("#1565C0", "#C62828", "#6A1B9A", "#00838F", "#EF6C00", "#2E7D32", "#AD1457", "#6D4C41", "#D7C9A7"),
                     c(lideres$prov_nom, otro))
oscuro <- setNames(colorspace::darken(col_prov[lideres$prov_nom], 0.45), lideres$exp)
mundo <- as.data.table(map_data("world"))
mundo[, iso3 := countrycode::countrycode(region, "country.name", "iso3c", warn = FALSE)]
mundo[region == "Taiwan", iso3 := "TWN"]
mundo <- merge(mundo, top1[, .(iso3 = imp, prov_mapa, w)], by = "iso3", all.x = TRUE, sort = FALSE)
setorder(mundo, group, order)
lider_pol <- mundo[iso3 %in% lideres$exp]
lider_pol[, color := oscuro[iso3]]
g <- ggplot(mundo, aes(long, lat, group = group)) +
  geom_polygon(data = mundo[is.na(prov_mapa)], fill = "grey82", colour = "grey55", linewidth = 0.1) +
  geom_polygon(data = mundo[!is.na(prov_mapa)], aes(fill = prov_mapa, alpha = w), colour = "white", linewidth = 0.08) +
  geom_polygon(data = lider_pol, fill = lider_pol$color, colour = "black", linewidth = 0.35) +
  scale_fill_manual(values = col_prov, name = "Proveedor principal") +
  scale_alpha_continuous(range = c(0.45, 1), limits = c(0, 0.8), oob = scales::squish, guide = "none") +
  coord_quickmap(ylim = c(-56, 84)) +
  labs(title = "¿De quién depende más cada país? Proveedor principal, 2021-23",
       subtitle = "Color: país que más le vende en alimentos, energía, minería y fertilizantes; más intenso = mayor participación.\nTono oscuro con borde negro: los ocho proveedores principales. Beige: su proveedor principal es otro país.",
       caption = "Gris con borde: país sin datos (fuera del panel). Valor en dólares, promedio 2021-23 (BACI).") +
  theme_void(base_size = 11) + theme(legend.position = "bottom") + guides(fill = guide_legend(nrow = 2))
ggsave(file.path(dir_fig, "08_8_mapa_proveedor_principal.png"), g, width = 13, height = 7, dpi = 200, bg = "white")

socios_grupo <- function(d, quien, socio, flujo) {
  d <- copy(d)[, g := grp[get(quien)]][, .(v = sum(v)), by = .(g, socio = get(socio))]
  d[, w := v / sum(v), by = g]
  d[, socio := nom_f(socio)]
  d[socio == "Emiratos Árabes Unidos", socio := "Emiratos"]
  d[, flujo := flujo]
}
sg_todo <- rbind(socios_grupo(m, "imp", "exp", "Importa desde"), socios_grupo(x_dest, "exp", "imp", "Exporta a"))
top_soc <- sg_todo[order(-w)][, .SD[1:6], by = .(g, flujo)][, .(socio = unique(socio)), by = flujo]
sg <- merge(sg_todo, top_soc, by = c("flujo", "socio"))
sg[, g := factor(sigla[g], levels = rev(sigla))]
sg[, flujo := factor(flujo, levels = c("Importa desde", "Exporta a"))]
orden <- sg[, .(w = max(w)), by = .(flujo, socio)][order(flujo, -w)][, eje := paste(socio, flujo, sep = "___")]
sg[, eje := factor(paste(socio, flujo, sep = "___"), levels = orden$eje)]
g <- ggplot(sg, aes(eje, g, fill = w)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = paste0(round(100 * w), " %"), colour = w > 0.12), size = 3.3, fontface = "bold") +
  facet_wrap(~flujo, scales = "free_x", ncol = 2) +
  scale_x_discrete(labels = function(x) sub("___.*", "", x)) +
  scale_fill_gradient(low = "#EAF2FB", high = "#1F4E79", labels = scales::percent, name = "Participación") +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15"), guide = "none") +
  labs(title = "¿Con quién comercia cada tipo de país?, 2021-23",
       subtitle = "Cada fila es un tipo de país; cada casilla, la parte de su comercio que va a ese socio o viene de él (los seis socios mayores de cada tipo).\nEjemplo: el 19 % de lo que exportan los países de energía y minerales va a China.",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 40, hjust = 1), legend.position = "bottom",
        strip.text = element_text(face = "bold", size = 12))
ggsave(file.path(dir_fig, "08_9_socios_por_grupo.png"), g, width = 12, height = 5.2, dpi = 200, bg = "white")

hh_imp <- m[, .(hhi_imp = sum(w^2)), by = .(iso3 = imp)]
hh_exp <- x_dest[, .(hhi_exp = sum(w^2)), by = .(iso3 = exp)]
top_exp <- x_dest[order(exp, -w)][, .SD[1], by = exp][, .(iso3 = exp, comprador = imp, w_comp = w)]
dep <- merge(top1[, .(iso3 = imp, proveedor = exp, w_prov = w)], hh_imp, by = "iso3")
dep <- merge(dep, top_exp, by = "iso3", all.x = TRUE)
dep <- merge(dep, hh_exp, by = "iso3", all.x = TRUE)
dep <- merge(dep, prov[, .(iso3 = exp, n10, sh)], by = "iso3", all.x = TRUE)
dep[is.na(n10), `:=`(n10 = 0L, sh = 0)]
bil <- s3[, .(v = sum(v) / 3), by = .(exp, imp)]
dep[, X := bil[.(dep$iso3, dep$proveedor), on = .(exp, imp)]$v]
dep[, M := bil[.(dep$proveedor, dep$iso3), on = .(exp, imp)]$v]
dep[is.na(X), X := 0]
dep[, ntb_prov := (X - M) / (X + M)]
dep <- merge(dep, dicc[, .(iso3, num, pais, grupo, rol)], by = "iso3")
rho <- cor(dep$n10, dep$w_prov, method = "spearman")
lab <- dep[n10 >= 8 | w_prov >= 0.6 | rol != "genérico"]
g <- ggplot(dep, aes(n10, w_prov)) +
  geom_point(aes(fill = grupo, shape = rol), size = 4.4, colour = "grey20", stroke = 0.3, alpha = 0.9) +
  geom_text(aes(label = num), size = 1.7, colour = "white", fontface = "bold") +
  geom_label_repel(data = lab, aes(label = paste(num, pais)), size = 2.7, label.size = 0.1, max.overlaps = 40, box.padding = 0.4) +
  scale_shape_manual(values = c(especial = 22, `típico` = 23, `genérico` = 21), guide = "none") +
  scale_fill_manual(values = pal, name = NULL) +
  guides(fill = guide_legend(nrow = 2, override.aes = list(shape = 21, size = 4))) +
  scale_x_continuous(trans = "log1p", breaks = c(0, 1, 2, 5, 10, 20, 40)) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "¿Los países de los que otros dependen dependen a su vez de alguien?, 2021-23",
       subtitle = sprintf("Eje X: países que le compran al menos el 10 %% de sus importaciones. Eje Y: peso de su propio proveedor principal.\nCorrelación de Spearman = %.2f: los proveedores centrales tienen compras diversificadas.", rho),
       x = "Países que dependen de él (escala logarítmica)", y = "Dependencia de su proveedor principal",
       caption = "Número = país en el diccionario (anexo). Cuadrado: caso especial; rombo: país típico del grupo.") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
ggsave(file.path(dir_fig, "08_10_centralidad_vs_dependencia.png"), g, width = 11, height = 7.5, dpi = 200, bg = "white")

tabla <- dep[order(num), .(num, iso3, pais, grupo = sigla[as.character(grupo)], proveedor = nom_f(proveedor), w_prov = round(w_prov, 3),
                           hhi_imp = round(hhi_imp, 3), comprador = nom_f(comprador), w_comp = round(w_comp, 3), hhi_exp = round(hhi_exp, 3),
                           ntb_prov = round(ntb_prov, 2), dependen_de_el = n10)]
fwrite(tabla, file.path(dir_proc, "dependencia_paises.csv"))
fwrite(prov[, .(rango, iso3 = exp, pais, grupo, participacion = round(sh, 4), acumulado = round(cum, 4), dependen_10 = n10, dependen_25 = n25, principal_de = n_top)],
       file.path(dir_proc, "proveedores_pareto.csv"))

anual <- sectores[exp != imp & imp %in% pan, .(v = sum(v)), by = .(t, imp, exp)][, w := v / sum(v), by = .(t, imp)]
anual_top <- anual[order(t, imp, -w)][, .SD[1:3], by = .(t, imp)][!is.na(exp)]
co <- A$coords[, c("iso3", "anio", dims), with = FALSE]
co <- merge(co, panel[, .(iso3, anio, grupo = sigla[as.character(grupo)])], by = c("iso3", "anio"))
tri <- A$coords[trienio == "2021-23", lapply(.SD, mean), by = iso3, .SDcols = dims]
Dm <- as.matrix(dist(tri[, ..dims])); dimnames(Dm) <- list(tri$iso3, tri$iso3)
ind <- panel[trienio == "2021-23", .(alim = mean(alim_total_kcal), fert = mean(ins_fertilizantes), ener = mean(ener_total),
                                     refi = mean(cad_refinado), crudo = mean(cad_crudo), mineral = mean(min_mineral), metal = mean(min_metal),
                                     elaborado = mean(min_elaborado), primario = mean(exp_primario)), by = .(iso3, continente)]
r3 <- function(x) round(x, 3)
paises_json <- lapply(dicc[order(num)]$iso3, function(p) {
  d <- dicc[iso3 == p]; i <- ind[iso3 == p]; t1 <- tabla[iso3 == p]
  imp5 <- m[imp == p][order(-w)][1:5][!is.na(exp)]; exp5 <- x_dest[exp == p][order(-w)][1:5][!is.na(imp)]
  vec <- sort(Dm[p, setdiff(colnames(Dm), p)])[1:5]
  list(iso3 = p, num = d$num, nombre = d$pais, grupo = sigla[as.character(d$grupo)], rol = as.character(d$rol), continente = i$continente,
       indicadores = lapply(i[, -c("iso3", "continente")], r3),
       hhi_imp = t1$hhi_imp, hhi_exp = t1$hhi_exp, dependen_de_el = t1$dependen_de_el, ntb_proveedor = t1$ntb_prov,
       importa_de = lapply(seq_len(nrow(imp5)), function(k) list(socio = nom_f(imp5$exp[k]), w = r3(imp5$w[k]))),
       exporta_a = lapply(seq_len(nrow(exp5)), function(k) list(socio = nom_f(exp5$imp[k]), w = r3(exp5$w[k]))),
       vecinos = lapply(names(vec), function(q) list(pais = nom_f(q), grupo = sigla[grp[q]], d = r3(vec[[q]]))),
       anual = lapply(split(co[iso3 == p], by = "anio"), function(z) {
         tp <- anual_top[imp == p & t == z$anio]
         list(anio = z$anio, D1 = r3(z$D1), D2 = r3(z$D2), D3 = r3(z$D3), grupo = z$grupo,
              proveedores = lapply(seq_len(nrow(tp)), function(k) list(socio = nom_f(tp$exp[k]), w = r3(tp$w[k]))))
       }))
})
par_sec <- ms[, .(v = sum(v)), by = .(exp, sector)][, sh := v / sum(m$v)]
par_sec <- dcast(par_sec[exp %in% prov[1:40]$exp], exp ~ sector, value.var = "sh", fill = 0)
pareto_json <- merge(prov[1:40, .(pais, iso3 = exp, grupo = fifelse(is.na(grupo), "Sin grupo", sigla[grupo]), sh = r3(sh), cum = r3(cum), n10, n_top, rango)],
                     par_sec[, .(iso3 = exp, alimentos = r3(alimentos), energia = r3(energia), mineria = r3(mineria), fertilizantes = r3(insumos))],
                     by = "iso3")[order(rango)][, rango := NULL]
dir.create("presentacion", showWarnings = FALSE)
write_json(list(grupos = lapply(names(sigla), function(g) list(sigla = sigla[[g]], nombre = g, color = pal[[g]])),
                ejes = A$lectura, pareto = pareto_json,
                n80 = n80, n_proveedores = nrow(prov), paises = paises_json),
           file.path("presentacion", "datos.json"), auto_unbox = TRUE, digits = NA)

saveRDS(list(proveedores = prov, n80 = n80, dep = dep, rho = rho, por_sector = ps, socios_grupo = sg_todo),
        file.path(dir_proc, "dependencia.rds"))
