# Base armonizada Latinobarometro 2020, 2023 y 2024 para Bolivia, Colombia, Ecuador y Peru.
# Cada variable une las preguntas que miden lo mismo aunque cambien de codigo entre olas.
# Codigos verificados contra los cuestionarios y etiquetas de cada ola (dic 2026).
#
# Rscript R/04_datos_3olas.R   (desde la raiz del proyecto) -> data/lb_andinos_3olas.rds

suppressPackageStartupMessages({ library(dplyr); library(haven) })
raw <- "data/raw"
a <- readRDS(file.path(raw, "latinobarometro-2020-esp-r-rds-v-0/Latinobarometro_2020_Esp_Rds_v1_0.rds"))
b <- readRDS(file.path(raw, "latinobarometro-2023-rds-v1-0/Latinobarometro_2023_Esp_Rds_v1_0.rds"))
c24 <- read.csv(file.path(raw, "lb2024/Latinobarometro_2024_Csv_esp_v20250817.csv"),
                sep = ";", check.names = FALSE, fileEncoding = "UTF-8")

#                      2020          2023          2024
mapa <- rbind(
  pais        = c("idenpa",     "idenpa",     "IDENPA"),
  wt          = c("wt",         "wt",         "WT"),
  edad        = c("edad",       "edad",       "EDAD"),
  sexo        = c("sexo",       "sexo",       "SEXO"),
  pref        = c("p10stgbs",   "P10STGBS",   "P11STGBS"),    # democracia preferible / autoritario / da lo mismo
  churchill   = c("p20st_a",    "P18ST_A",    "P18ST.A"),     # puede tener problemas pero es el mejor sistema (1-4)
  tolerancia  = c("p22stm_b",   "P18STM_B",   "P18ST.B"),     # no me importaria gob. no democratico (1-4)
  economia    = c("p4stgbs",    "P5STGBS",    "P6STGBS"),     # situacion economica ACTUAL del pais (1 muy buena - 5 muy mala)
  progreso    = c("p2st",       "P2ST",       "P2ST"),        # progresando / estancado / retroceso
  conf_ffaa   = c("P13STGBS_A", "P13STGBS_A", "P14STGBS.A"),  # 1 mucha - 4 ninguna
  conf_cong   = c("p13st_d",    "P13ST_D",    "P14ST.D"),
  conf_gob    = c("p13st_e",    "P13ST_E",    "P14ST.E"),
  conf_pres   = c("p13st_i",    "P13ST_I",    "P14ST.I"),
  conf_part   = c("p13st_g",    "P13ST_G",    "P14ST.G"),
  conf_jud    = c("p13st_f",    "P13ST_F",    "P14ST.F"),
  conf_pol    = c("P13STGBS_B", "P13STGBS_B", "P14STGBS.B"),
  aprobacion  = c("p17stgbs",   "P15STGBS",   "P15STGBS"),    # 1 aprueba, 2 no
  corrupcion  = c("p70st",      "P60ST",      "P55ST"),       # avance contra la corrupcion: 1 mucho - 4 nada
  ideologia   = c("p18st",      "P16ST",      "P16ST"),       # 0-10, 97 = ninguno
  interes     = c("p46stgbs",   "P40STGBS",   "P36STGBS"),    # 1 muy interesado - 4 nada
  satisf      = c("P11STGBS_A", "P11STGBS_A", "P12STGBS.A"),  # 1 muy satisfecho - 4 nada
  educacion   = c("reeduc_1",   "REEEDUC_1",  "REEDUC.1"),    # 1 analfabeto - 7 superior completa
  clase       = c("s1",         "S2",         "S2")           # 1 alta - 5 baja
)
colnames(mapa) <- c("2020", "2023", "2024")
andinos <- c(Bolivia = 68, Colombia = 170, Ecuador = 218, Peru = 604)

extrae <- function(d, anio) {
  out <- lapply(rownames(mapa), function(v) as.numeric(zap_labels(d[[mapa[v, anio]]])))
  out <- as.data.frame(setNames(out, rownames(mapa)))
  out$anio <- as.integer(anio)
  out
}
lb <- bind_rows(extrae(a, "2020"), extrae(b, "2023"), extrae(c24, "2024")) |>
  filter(pais %in% andinos) |>
  mutate(pais = factor(names(andinos)[match(pais, andinos)], levels = names(andinos)))

# Ideologia: se guarda la no respuesta ANTES de limpiar los negativos
lb$ideo_cat <- with(lb, case_when(
  ideologia %in% 0:3  ~ "Izquierda",
  ideologia %in% 4:6  ~ "Centro",
  ideologia %in% 7:10 ~ "Derecha",
  ideologia == 97 | ideologia %in% c(-1, -2, -5) ~ "No se ubica"))
lb$ideo_cat <- factor(lb$ideo_cat, levels = c("Centro", "Izquierda", "Derecha", "No se ubica"))

# Resto: codigos negativos (no sabe, no responde, no aplica) y "sin dato" = NA
neg <- setdiff(rownames(mapa), c("pais", "wt"))
lb[neg] <- lapply(lb[neg], function(x) { x[x < 0] <- NA; x })
lb$educacion[lb$educacion == 0] <- NA
lb$ideologia[lb$ideologia == 97] <- NA

stopifnot(all(lb$pref %in% c(1:3, NA)), all(lb$churchill %in% c(1:4, NA)), all(lb$tolerancia %in% c(1:4, NA)))
cat("Casos por pais y ano:\n"); print(table(lb$pais, lb$anio))
cat("\nPerdidos por variable (%):\n"); print(round(100 * colMeans(is.na(lb[, c(neg, "ideo_cat")])), 1))
saveRDS(lb, "data/lb_andinos_3olas.rds")
