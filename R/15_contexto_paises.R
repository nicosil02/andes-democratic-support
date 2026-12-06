# Preferencia y satisfaccion con la democracia por pais andino y ola (Latinobarometro, ponderado).
suppressPackageStartupMessages({ library(dplyr); library(haven) })
raw <- "data/raw"
a <- readRDS(file.path(raw, "latinobarometro-2020-esp-r-rds-v-0/Latinobarometro_2020_Esp_Rds_v1_0.rds"))
b <- readRDS(file.path(raw, "latinobarometro-2023-rds-v1-0/Latinobarometro_2023_Esp_Rds_v1_0.rds"))
c24 <- read.csv(file.path(raw, "lb2024/Latinobarometro_2024_Csv_esp_v20250817.csv"),
                sep = ";", check.names = FALSE, fileEncoding = "UTF-8")
num <- function(x) as.numeric(gsub(",", ".", zap_labels(x)))
ola <- function(d, anio, id, w, pref, sat) data.frame(anio = anio, id = num(d[[id]]), w = num(d[[w]]),
                                                     pref = num(d[[pref]]), sat = num(d[[sat]]))
lb <- bind_rows(ola(a, 2020, "idenpa", "wt", "p10stgbs", "P11STGBS_A"),
                ola(b, 2023, "idenpa", "wt", "P10STGBS", "P11STGBS_A"),
                ola(c24, 2024, "IDENPA", "WT", "P11STGBS", "P12STGBS.A")) |>
  filter(id %in% c(68, 170, 218, 604)) |>
  mutate(pais = c(`68` = "Bolivia", `170` = "Colombia", `218` = "Ecuador", `604` = "Peru")[as.character(id)])
pct <- function(x, w, si, validos) { ok <- x %in% validos; round(100 * sum(w[ok & x %in% si]) / sum(w[ok]), 1) }
res <- lb |> group_by(pais, anio) |>
  summarise(prefiere = pct(pref, w, 1, 1:3), satisfecho = pct(sat, w, 1:2, 1:4), .groups = "drop")
write.csv(res, "output/contexto_paises.csv", row.names = FALSE)
print(as.data.frame(res))
