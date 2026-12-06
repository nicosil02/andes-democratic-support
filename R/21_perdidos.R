# Revision (ronda 2): casos perdidos por datos faltantes en los predictores.
# Compara la composicion de clases (posteriores del paso 1) de incluidos y excluidos, cuenta los
# faltantes por variable y reestima sin la variable con mas faltantes en la muestra ampliada.
# Rscript R/21_perdidos.R -> output/perdidos.csv
source("R/dos_pasos_base.R")
lb0 <- readRDS("data/lb_andinos_3olas.rds"); lb0 <- lb0[rowSums(!is.na(lb0[, c("churchill", "tolerancia", "pref")])) > 0, ]
post <- m3$posterior[, ord]; colnames(post) <- clases
cat("Total con indicadores:", nrow(lb0), " incluidos:", sum(ok), " excluidos:", sum(!ok), "\n")
comp <- rbind(Incluidos = colMeans(post[ok, ]), Excluidos = colMeans(post[!ok, ]))
print(round(100 * comp, 1))
# faltantes por variable, recomputando d sin filtrar
d_all <- lb0 |> mutate(economia = r01(economia, 5), progreso = r01(progreso, 3), corrupcion = r01(corrupcion, 4),
  interes = r01(interes, 4), conf_repr = rowMeans(cbind(r01(conf_cong, 4), r01(conf_part, 4), r01(conf_jud, 4))),
  educacion = (educacion - 1) / 6, clase_s = r01(clase, 5), aprueba = as.integer(aprobacion == 1),
  mujer = as.integer(sexo == 2), edad_g = cut(edad, c(15, 29, 59, Inf), labels = c("16-29", "30-59", "60+")),
  pais_anio = interaction(pais, anio, drop = TRUE))
na <- sort(sapply(todas, function(v) sum(is.na(d_all[[v]]))), decreasing = TRUE); print(na)
peor <- names(na)[1]; v2 <- setdiff(todas, peor)
L0 <- sapply(ord, function(s) { p <- rep(1, nrow(lb0)); for (j in c("churchill", "tolerancia", "pref")) { v <- lb0[[j]]; p <- p * ifelse(is.na(v), 1, m3$probs[[j]][s, v]) }; p })
ok2 <- complete.cases(d_all[, v2]); cat("Sin", peor, ": N =", sum(ok2), "\n")
mA <- ajusta(v2, L[, ], d)                 # misma muestra, sin la variable
mB <- ajusta(v2, L0[ok2, ], d_all[ok2, ])  # muestra ampliada
key <- c("educacion", "clase_s", "interes", "economia", "progreso", "corrupcion", "conf_repr", "aprueba")
key <- intersect(key, rownames(mA$B))
out <- data.frame(var = key, amb_misma = exp(mA$B[key, 1]), amb_ampliada = exp(mB$B[key, 1]),
                  ind_misma = exp(mA$B[key, 2]), ind_ampliada = exp(mB$B[key, 2]))
print(out, digits = 2, row.names = FALSE)
write.csv(list(comp = comp), "output/perdidos_comp.csv"); write.csv(out, "output/perdidos.csv", row.names = FALSE)
