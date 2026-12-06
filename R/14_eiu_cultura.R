# Figura: puntaje de cultura politica del Democracy Index (EIU) en los cuatro paises andinos.
# Valores copiados de la tabla de cada informe anual de la EIU (2019, 2021, 2022, 2023, 2024).
# 2020: no se pudo verificar el informe. 2025: el informe no publica las categorias por pais.
suppressPackageStartupMessages(library(ggplot2))
eiu <- data.frame(
  pais = rep(c("Colombia", "Peru", "Ecuador", "Bolivia"), each = 5),
  anio = rep(c(2019, 2021, 2022, 2023, 2024), 4),
  cultura = c(5.63, 3.75, 3.75, 3.75, 3.13,
              5.63, 3.75, 3.13, 3.13, 2.50,
              4.38, 2.50, 1.88, 1.88, 1.88,
              3.75, 2.50, 1.25, 1.25, 1.88))
write.csv(eiu, "output/eiu_cultura.csv", row.names = FALSE)

cols <- c(Bolivia = "#00703C", Colombia = "#E0A800", Ecuador = "#034EA2", Peru = "#D91023")   # colores de bandera, iguales en la Figura 5
fin <- subset(eiu, anio == 2024)
fin$y <- fin$cultura + c(0.15, 0.15, -0.2, 0.2)   # separa Ecuador y Bolivia, empatados en 2024
# valores: Colombia y Ecuador arriba, Peru y Bolivia abajo; un solo rotulo cuando dos paises empatan
eiu$dy <- ifelse(eiu$pais %in% c("Colombia", "Ecuador") | (eiu$pais == "Peru" & eiu$anio == 2024), 0.3, -0.3)
val <- eiu[!duplicated(eiu[c("anio", "cultura")]), ]
val$dy[val$anio == 2021 & val$pais == "Colombia"] <- 0.3
comp <- duplicated(eiu[c("anio", "cultura")]) | duplicated(eiu[c("anio", "cultura")], fromLast = TRUE)
val$comp <- paste(val$anio, val$cultura) %in% paste(eiu$anio, eiu$cultura)[comp]   # valor compartido: en gris
g <- ggplot(eiu, aes(anio, cultura, colour = pais, shape = pais)) +
  geom_line() + geom_point(size = 2) +
  geom_text(data = subset(val, !comp), aes(y = cultura + dy, label = sprintf("%.2f", cultura)), size = 2.8,
            family = "serif", show.legend = FALSE) +
  geom_text(data = subset(val, comp), aes(y = cultura + dy, label = sprintf("%.2f", cultura)), size = 2.8,
            family = "serif", colour = "grey30") +
  geom_text(data = fin, aes(y = y, label = pais), x = 2024.35, hjust = 0, size = 3.3, family = "serif") +
  scale_x_continuous(NULL, breaks = c(2019, 2021, 2022, 2023, 2024), limits = c(2019, 2025)) +
  scale_y_continuous("Political culture score (0-10)", limits = c(0, 7), breaks = 0:7) +
  scale_colour_manual(values = cols) + scale_shape_manual(values = c(16, 17, 15, 18)) +
  theme_minimal(base_size = 10, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), legend.position = "none")
ggsave("output/fig1_cultura.png", g, width = 5.5, height = 3.2, dpi = 300, bg = "white")
