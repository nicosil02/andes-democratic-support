# Revision (ronda 2): estilo de respuesta medido FUERA del modelo de clases. Indice = proporcion de
# respuestas extremas ("mucha" o "ninguna") en cuatro items de confianza que no entran en el modelo
# (fuerzas armadas, gobierno, presidente, policia). Se agrega como control al modelo completo.
# Rscript R/19_extremos.R -> output/coef_extremos.csv
source("R/dos_pasos_base.R")
ex <- c("conf_ffaa", "conf_gob", "conf_pres", "conf_pol")
raw <- readRDS("data/lb_andinos_3olas.rds"); raw <- raw[rowSums(!is.na(raw[, c("churchill", "tolerancia", "pref")])) > 0, ][ok, ]
E <- sapply(ex, function(v) ifelse(is.na(raw[[v]]), NA, raw[[v]] %in% c(1, 4)))
d$extremos <- rowMeans(E, na.rm = TRUE)
ok3 <- !is.na(d$extremos); cat("N con indice:", sum(ok3), " media:", round(mean(d$extremos[ok3]), 2), "\n")
m0 <- ajusta(todas, L[ok3, ], d[ok3, ]); m1 <- ajusta(c(todas, "extremos"), L[ok3, ], d[ok3, ])
tab <- function(m, lab) { k <- nrow(m$B); se <- sqrt(diag(m$V))
  data.frame(modelo = lab, var = rownames(m$B), amb = exp(m$B[, 1]), amb_li = exp(m$B[, 1] - 1.96 * se[1:k]), amb_ls = exp(m$B[, 1] + 1.96 * se[1:k]),
             ind = exp(m$B[, 2]), ind_li = exp(m$B[, 2] - 1.96 * se[k + 1:k]), ind_ls = exp(m$B[, 2] + 1.96 * se[k + 1:k])) }
r <- rbind(tab(m0, "sin indice"), tab(m1, "con indice")); r <- r[!grepl("pais_anio|Intercept|edad|mujer|ideo", r$var), ]
print(r, digits = 2, row.names = FALSE)
write.csv(r, "output/coef_extremos.csv", row.names = FALSE)
