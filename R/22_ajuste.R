# Estadisticos de ajuste del modelo completo y del modelo con satisfaccion (Tabla A9 del apendice):
# N, log-verosimilitud, AIC, BIC, pseudo-R2 de McFadden y LR frente al modelo nulo en la misma muestra.
# Rscript R/22_ajuste.R -> output/ajuste_modelos.csv
source("R/dos_pasos_base.R")
fit <- function(vars, L, d, lab) {
  m <- ajusta(vars, L, d); m0 <- ajusta(character(0), L, d); n <- nrow(d)
  lr <- 2 * (m$ll - m0$ll); df <- m$k - m0$k
  data.frame(modelo = lab, N = n, ll = m$ll, AIC = -2 * m$ll + 2 * m$k, BIC = -2 * m$ll + m$k * log(n),
             R2_McFadden = 1 - m$ll / m0$ll, LR = lr, df = df, p = pchisq(lr, df, lower.tail = FALSE))
}
ok2 <- !is.na(d$satisf)
r <- rbind(fit(todas, L, d, "completo"), fit(c(todas, "satisf"), L[ok2, ], d[ok2, ], "con satisfaccion"))
print(r, digits = 6); write.csv(r, "output/ajuste_modelos.csv", row.names = FALSE)
