# Figuras del articulo (JPLA): PNG a 300 dpi, sin titulos dentro (el titulo va en el pie).
# Lee solo salidas de R/07 y R/08. Rscript R/11_figuras.R -> output/fig*.png
suppressPackageStartupMessages({ library(ggplot2); library(dplyr) })
tipos <- c(Democrata = "Declared democrats", Ambivalente = "Ambivalents", Indiferente = "Indifferents")
col <- c("Declared democrats" = "#0072B2", "Ambivalents" = "#E69F00", "Indifferents" = "#D55E00")   # Okabe-Ito
shp <- c("Declared democrats" = 16, "Ambivalents" = 17, "Indifferents" = 15)
tema <- theme_minimal(base_size = 10, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom", legend.title = element_blank(),
        strip.text = element_text(face = "bold", hjust = 0))
guarda <- function(p, f, w, h) ggsave(file.path("output", f), p, width = w, height = h, dpi = 300, bg = "white")

# ---- Figura 1: perfil de los tipos. Barras con valores: una columna por tipo, filas agrupadas por pregunta
pf0 <- read.csv("output/perfil_clases.csv")
lab_tipo <- setNames(sprintf("%s (%.0f%%)", tipos[pf0$clase], pf0$tamano), tipos[pf0$clase])
pf <- data.frame(tipo = rep(tipos[pf0$clase], 5),
  preg = rep(c("Democracy is the best system", "Would accept a non-democratic
government that solves problems",
               rep("Regime preference", 3)), each = 3),
  item = rep(c("Democracy is the best system
(agrees)", "Would accept a non-democratic
government that delivers (agrees)",
               "Prefers democracy", "Authoritarian government
sometimes preferable", "Regime makes no difference"), each = 3),
  p = c(pf0$churchill_acuerdo, pf0$tolera_no_dem, pf0$prefiere_dem, pf0$autorit_a_veces, pf0$da_lo_mismo))
pf$preg <- factor(pf$preg, unique(pf$preg)); pf$item <- factor(pf$item, rev(unique(pf$item)))
pf$tipo <- factor(lab_tipo[pf$tipo], lab_tipo)
f1 <- ggplot(pf, aes(p, item, fill = tipo)) + geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.0f", p)), hjust = -0.2, size = 3, family = "serif") +
  facet_grid(preg ~ tipo, scales = "free_y", space = "free_y") +
  scale_x_continuous("Probability of the response (%)", limits = c(0, 112), breaks = c(0, 50, 100)) +
  scale_y_discrete(NULL) + scale_fill_manual(values = setNames(col, lab_tipo), guide = "none") + tema +
  theme(strip.text.y = element_blank(), strip.clip = "off",
        panel.grid.major.y = element_blank(), panel.spacing.x = unit(1, "lines"), panel.spacing.y = unit(0.9, "lines"))
guarda(f1, "fig1_perfiles.png", 6.5, 3.8)

# ---- Figura 2: tamano de los tipos por pais y ano (ponderado)
tm <- read.csv("output/clases_pais_anio.csv") |>
  tidyr::pivot_longer(c(Democrata, Ambivalente, Indiferente), names_to = "tipo", values_to = "p") |>
  mutate(tipo = factor(tipos[tipo], tipos), pais = recode(pais, Peru = "Peru"))
# Barras apiladas al 100% con el valor de cada tipo dentro: una barra por pais y ano
f2 <- ggplot(tm, aes(p, factor(anio, c(2024, 2023, 2020)), fill = tipo)) +
  geom_col(width = 0.72, colour = "white", linewidth = 0.3, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = sprintf("%.0f", p), colour = tipo == "Ambivalents", group = tipo), size = 3, family = "serif",
            position = position_stack(vjust = 0.5, reverse = TRUE), show.legend = FALSE) +
  facet_grid(pais ~ ., switch = "y") +
  scale_x_continuous("Share of respondents (%)", breaks = seq(0, 100, 25), expand = expansion(mult = c(0, 0.02))) +
  scale_y_discrete(NULL) + scale_fill_manual(values = col) +
  scale_colour_manual(values = c(`TRUE` = "black", `FALSE` = "white"), guide = "none") + tema +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, face = "bold", hjust = 1),
        panel.grid.major.y = element_blank(), panel.spacing.y = unit(0.5, "lines"))
guarda(f2, "fig2_tamanos.png", 6.3, 4.2)

# ---- Figura 3: efectos marginales promedio del modelo completo
et <- c("Educacion (min a max)" = "Education", "Clase subjetiva (baja a alta)" = "Subjective social class",
  "Edad 30-59 vs 16-29" = "Age 30-59 (ref. 16-29)", "Edad 60+ vs 16-29" = "Age 60+ (ref. 16-29)", "Mujer" = "Woman",
  "Interes en la politica (nada a muy)" = "Interest in politics", "Izquierda vs centro" = "Left (ref. centre)",
  "Derecha vs centro" = "Right (ref. centre)", "No se ubica vs centro" = "No placement (ref. centre)",
  "Economia (muy mala a muy buena)" = "Economy", "Progreso (retroceso a progresa)" = "Country progressing",
  "Avance contra corrupcion (nada a mucho)" = "Progress against corruption",
  "Confianza inst. representativas (min a max)" = "Trust in representative institutions",
  "Aprueba al presidente" = "Approves of the president")
bloque <- c(rep("Resources", 5), rep("Engagement", 4), rep("Performance", 3), "Trust", "Approval")
am <- read.csv("output/ame_dos_pasos.csv") |>
  mutate(var = factor(et[contraste], rev(et)), tipo = factor(tipos[clase], tipos),
         bloque = factor(bloque[match(contraste, names(et))], unique(bloque)))
# Una figura por hipotesis: razones de chances de cada tipo fragil frente a democratas declarados
# (coeficientes del paso 2, R/16), escala logaritmica, valor alineado a la derecha
mv <- c(educacion = "Educacion (min a max)", clase_s = "Clase subjetiva (baja a alta)", interes = "Interes en la politica (nada a muy)",
  conf_repr = "Confianza inst. representativas (min a max)", economia = "Economia (muy mala a muy buena)",
  progreso = "Progreso (retroceso a progresa)", corrupcion = "Avance contra corrupcion (nada a mucho)",
  aprueba = "Aprueba al presidente", "ideo_catNo se ubica" = "No se ubica vs centro",
  ideo_catIzquierda = "Izquierda vs centro", ideo_catDerecha = "Derecha vs centro")
largo <- function(cf) rbind(
  data.frame(contraste = mv[cf$var], tipo = tipos[2], b = cf$amb_dem, se = cf$se1, pais = cf$pais),
  data.frame(contraste = mv[cf$var], tipo = tipos[3], b = cf$ind_dem, se = cf$se2, pais = cf$pais)) |>
  filter(!is.na(contraste)) |>
  mutate(OR = exp(b), li = exp(b - 1.96 * se), ls = exp(b + 1.96 * se), tipo = factor(tipo, tipos))
cf <- read.csv("output/coeficientes.csv"); cf$pais <- NA; co <- largo(cf)
ejeOR <- scale_x_log10("Odds ratio relative to declared democrats (log scale)", breaks = c(0.1, 0.25, 0.5, 1, 2, 4),
                       labels = c("0.1", "0.25", "0.5", "1", "2", "4"))
fig_h <- function(vars, archivo) {
  d <- co[co$contraste %in% vars, ]
  d$var <- factor(et[d$contraste], rev(et[vars]))
  dg <- position_dodge(width = 0.75)
  g <- ggplot(d, aes(OR, var, colour = tipo, shape = tipo, group = factor(tipo, rev(tipos)))) +
    geom_vline(xintercept = 1, colour = "grey50") +
    geom_linerange(aes(xmin = li, xmax = ls), position = dg, linewidth = 0.6) +
    geom_point(size = 2.2, position = dg) +
    geom_text(aes(x = 7, label = sprintf("%.2f", OR)), position = dg, hjust = 1, size = 3.3,
              family = "serif", show.legend = FALSE) +
    ejeOR + coord_cartesian(xlim = c(0.12, 7)) +
    scale_y_discrete(NULL) + scale_colour_manual(values = col) + scale_shape_manual(values = shp) +
    tema + theme(legend.position = "top", legend.margin = margin(0, 0, 0, 0), panel.grid.major.y = element_blank())
  guarda(g, archivo, 6.5, 0.9 + 0.48 * length(vars))
}
fig_h(c("Educacion (min a max)", "Clase subjetiva (baja a alta)", "Interes en la politica (nada a muy)",
        "Confianza inst. representativas (min a max)"), "fig3a_h1.png")
fig_h(c("Economia (muy mala a muy buena)", "Progreso (retroceso a progresa)", "Avance contra corrupcion (nada a mucho)",
        "Aprueba al presidente"), "fig3b_h2h3.png")
fig_h(c("No se ubica vs centro", "Izquierda vs centro", "Derecha vs centro"), "fig3c_h4.png")

# ---- Figura 4: razones de chances por pais de los predictores clave
cp <- read.csv("output/coef_por_pais.csv")
ep <- largo(cp) |> filter(contraste %in% c("Educacion (min a max)", "Interes en la politica (nada a muy)", "No se ubica vs centro",
  "Economia (muy mala a muy buena)", "Avance contra corrupcion (nada a mucho)", "Confianza inst. representativas (min a max)",
  "Aprueba al presidente")) |> mutate(var = factor(et[contraste], rev(et[unique(contraste)])))
f4 <- ggplot(ep, aes(OR, var, colour = pais, shape = pais, group = factor(pais, rev(sort(unique(pais)))))) +
  geom_vline(xintercept = 1, colour = "grey50") +
  geom_pointrange(aes(xmin = li, xmax = ls), size = 0.4, position = position_dodge(width = 0.7)) +
  geom_text(aes(x = 9, label = sprintf("%.2f", OR)), position = position_dodge(width = 0.7), hjust = 1, size = 2.5,
            family = "serif", show.legend = FALSE) +
  facet_wrap(~ tipo) + ejeOR + coord_cartesian(xlim = c(min(ep$li), 9)) + scale_y_discrete(NULL) +
  scale_colour_manual(values = c(Bolivia = "#00703C", Colombia = "#E0A800", Ecuador = "#034EA2", Peru = "#D91023")) +
  scale_shape_manual(values = c(Bolivia = 16, Colombia = 17, Ecuador = 15, Peru = 18)) +
  tema
guarda(f4, "fig4_paises.png", 6.5, 5.4)
cat("ok\n")
