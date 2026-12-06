# Diagnostico rapido de predictores: cuanto explica cada bloque y si hay variables redundantes.
# Usa asignacion modal de la LCA de 3 clases (sesgo conocido hacia cero): sirve para decidir
# que variables entran, no para reportar coeficientes. El modelo final ira con correccion de dos pasos.

suppressPackageStartupMessages({ library(dplyr); library(nnet) })
lb  <- readRDS("data/lb_andinos_3olas.rds")
lb  <- lb[rowSums(!is.na(lb[, c("churchill", "tolerancia", "pref")])) > 0, ]
m3  <- readRDS("data/lca_3olas.rds")$modelos[[3]]
stopifnot(nrow(m3$posterior) == nrow(lb))

# Etiquetas por perfil, no por numero de clase
dem <- which.max(m3$probs$pref[, 1]); ind <- which.max(m3$probs$pref[, 3]); amb <- setdiff(1:3, c(dem, ind))
lb$tipo <- factor(c("Democrata", "Ambivalente", "Indiferente")[match(m3$predclass, c(dem, amb, ind))],
                   levels = c("Democrata", "Ambivalente", "Indiferente"))

# Escalas en sentido "mas = mejor / mas confianza / mas interes"
inv <- function(x, k) k + 1 - x
d <- lb |> mutate(
  economia = inv(economia, 5), progreso = inv(progreso, 3), corrupcion = inv(corrupcion, 4),
  across(starts_with("conf_"), ~ inv(.x, 4)), interes = inv(interes, 4), satisf = inv(satisf, 4),
  aprueba = as.integer(aprobacion == 1), clase_s = inv(clase, 5), mujer = as.integer(sexo == 2),
  edad_g = cut(edad, c(15, 29, 59, Inf), labels = c("16-29", "30-59", "60+")),
  pais_anio = interaction(pais, anio))

cat("Correlaciones entre confianzas y aprobacion (Spearman):\n")
print(round(cor(d[, c("conf_cong", "conf_gob", "conf_pres", "conf_part", "conf_jud", "conf_ffaa", "conf_pol", "aprueba")],
                use = "pairwise", method = "spearman"), 2))
cat("\nEconomia vs progreso:", round(cor(d$economia, d$progreso, use = "pairwise", method = "spearman"), 2), "\n")

bloques <- list(
  `1 Contexto (pais x ano)` = "pais_anio",
  `2 Recursos`              = c("educacion", "clase_s", "edad_g", "mujer"),
  `3 Involucramiento`       = c("interes", "ideo_cat"),
  `4 Desempeno`             = c("economia", "progreso", "corrupcion"),
  `5 Confianza`             = c("conf_cong", "conf_ffaa"),
  `6 Gobierno`              = "aprueba")
todas <- unlist(bloques)
cc <- d[complete.cases(d[, c("tipo", todas)]), ]
cat("\nN casos completos:", nrow(cc), "de", nrow(d), "\n")
nulo <- multinom(tipo ~ 1, cc, trace = FALSE)
r2 <- function(m) 1 - as.numeric(logLik(m)) / as.numeric(logLik(nulo))
vars <- c(); prev <- 0
for (b in names(bloques)) {
  vars <- c(vars, bloques[[b]])
  m <- multinom(reformulate(vars, "tipo"), cc, trace = FALSE, maxit = 1000)
  cat(sprintf("%-26s R2 McFadden acumulado = %.3f  (+%.3f)\n", b, r2(m), r2(m) - prev)); prev <- r2(m)
}
final <- m
z <- summary(final)$coefficients / summary(final)$standard.errors
cat("\nCoeficientes (z) del modelo completo, sin dummies pais-ano:\n")
print(round(t(z)[!grepl("pais_anio|Intercept", colnames(z)), ], 1))

# Que pasa si se suman las confianzas que hoy no estan
extra <- c("conf_gob", "conf_pres", "conf_part", "conf_jud", "conf_pol", "satisf")
cc2 <- d[complete.cases(d[, c("tipo", todas, extra)]), ]
base2 <- multinom(reformulate(todas, "tipo"), cc2, trace = FALSE, maxit = 1000)
nulo  <- multinom(tipo ~ 1, cc2, trace = FALSE)
cat(sprintf("\nModelo completo en N=%d: R2 = %.3f\n", nrow(cc2), r2(base2)))
for (v in extra) {
  m <- multinom(reformulate(c(todas, v), "tipo"), cc2, trace = FALSE, maxit = 1000)
  zz <- (summary(m)$coefficients / summary(m)$standard.errors)[, v]
  cat(sprintf("  + %-10s R2 = %.3f (+%.4f)  z amb = %5.1f  z ind = %5.1f\n", v, r2(m), r2(m) - r2(base2), zz[1], zz[2]))
}

# Precision de clasificacion (la medida de la tesis) contra la tasa sin informacion:
# acertar siempre con la clase mas grande. Precision balanceada = promedio de aciertos por clase.
prec <- function(m, dat) {
  p <- predict(m, dat); tab <- table(dat$tipo, p)
  c(precision = mean(p == dat$tipo), sin_info = max(prop.table(table(dat$tipo))),
    balanceada = mean(diag(tab) / rowSums(tab)), azar_balanceada = 1 / 3)
}
cat("\nPrecision del modelo completo (N =", nrow(cc), "):\n")
print(round(100 * prec(final, cc), 1))
print(table(observada = cc$tipo, predicha = predict(final, cc)))
