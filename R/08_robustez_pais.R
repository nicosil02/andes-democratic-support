# Robustez por pais: el modelo completo con efectos fijos de ano, AME con 300 simulaciones.
# Rscript R/08_robustez_pais.R  -> output/ame_por_pais.csv, output/coef_por_pais.csv

source("R/dos_pasos_base.R")

clave <- contr[c("Educacion (min a max)", "Interes en la politica (nada a muy)", "No se ubica vs centro",
                 "Economia (muy mala a muy buena)", "Avance contra corrupcion (nada a mucho)",
                 "Confianza inst. representativas (min a max)", "Aprueba al presidente")]
coefs <- list()
res <- do.call(rbind, lapply(levels(droplevels(d$pais)), function(p) {
  i <- d$pais == p
  m <- ajusta(c(setdiff(todas, "pais_anio"), "factor(anio)"), L[i, ], d[i, ])
  k <- nrow(m$B); se <- sqrt(diag(m$V))
  coefs[[p]] <<- data.frame(pais = p, var = rownames(m$B), amb_dem = m$B[, 1], se1 = se[1:k], ind_dem = m$B[, 2], se2 = se[k + 1:k])
  cbind(pais = p, N = sum(i), ame(m, d[i, ], clave, 300))
}))
write.csv(do.call(rbind, coefs), "output/coef_por_pais.csv", row.names = FALSE)
print(res, row.names = FALSE)
write.csv(res, "output/ame_por_pais.csv", row.names = FALSE)
