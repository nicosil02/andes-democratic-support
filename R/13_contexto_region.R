# Figura A1 del apendice: Andes frente al resto de America Latina en preferencia por la democracia,
# indiferencia ante el regimen y satisfaccion con la democracia (Latinobarometro 2020, 2023, 2024, ponderado).
# Rscript R/13_contexto_region.R -> output/contexto_region.csv, output/figA1_region.png
suppressPackageStartupMessages({ library(ggplot2); library(dplyr); library(haven) })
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
  mutate(grupo = ifelse(id %in% c(68, 170, 218, 604), "Andean countries", "Rest of Latin America"))
pct <- function(x, w, si, validos) { ok <- x %in% validos; 100 * sum(w[ok & x %in% si]) / sum(w[ok]) }
res <- lb |> group_by(anio, grupo) |>
  summarise(`Prefers democracy` = pct(pref, w, 1, 1:3),
            `Regime makes no difference` = pct(pref, w, 3, 1:3),
            `Satisfied with democracy` = pct(sat, w, 1:2, 1:4), .groups = "drop") |>
  tidyr::pivot_longer(-c(anio, grupo), names_to = "indicador", values_to = "p")
write.csv(res, "output/contexto_region.csv", row.names = FALSE)
print(res |> tidyr::pivot_wider(names_from = grupo, values_from = p), n = 9)

tema <- theme_minimal(base_size = 10, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom", legend.title = element_blank(),
        strip.text = element_text(face = "bold", hjust = 0))
res <- res |> group_by(anio, indicador) |> mutate(arriba = p == max(p)) |> ungroup()   # rotulo encima de la linea mas alta
fa <- ggplot(res, aes(anio, p, colour = grupo, shape = grupo)) + geom_line() + geom_point(size = 2) +
  geom_text(aes(label = round(p), vjust = ifelse(arriba, -0.9, 1.9)), size = 2.8, family = "serif", show.legend = FALSE) +
  facet_wrap(~ indicador, nrow = 1) +
  scale_x_continuous(NULL, breaks = c(2020, 2023, 2024)) +
  scale_y_continuous("Share of respondents (%)", limits = c(0, 70), breaks = seq(0, 70, 10)) +
  scale_colour_manual(values = c("Andean countries" = "#0072B2", "Rest of Latin America" = "grey55")) +
  scale_shape_manual(values = c("Andean countries" = 16, "Rest of Latin America" = 1)) + tema +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("output/figA1_region.png", fa, width = 6.3, height = 3.2, dpi = 300, bg = "white")
