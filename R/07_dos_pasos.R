# Modelo final en dos pasos (ver R/dos_pasos_base.R).
# Rscript R/07_dos_pasos.R  -> output/perfil_clases.csv, output/clases_pais_anio.csv,
#   output/bloques_dos_pasos.csv, output/ame_dos_pasos.csv, output/ame_satisf.csv,
#   output/ame_noubica_interes.csv

source("R/dos_pasos_base.R")

# ---- Perfil de las clases (paso 1) y su tamano por pais y ano (probabilidades posteriores)
pr <- m3$probs
perfil <- data.frame(clase = clases, tamano = 100 * m3$P[ord],
  churchill_acuerdo = 100 * rowSums(pr$churchill[ord, 1:2]),
  tolera_no_dem = 100 * rowSums(pr$tolerancia[ord, 1:2]),
  prefiere_dem = 100 * pr$pref[ord, 1], autorit_a_veces = 100 * pr$pref[ord, 2],
  da_lo_mismo = 100 * pr$pref[ord, 3])
print(perfil, digits = 3); write.csv(perfil, "output/perfil_clases.csv", row.names = FALSE)
post <- m3$posterior[, ord]; colnames(post) <- clases
tam <- data.frame(pais = lb$pais, anio = lb$anio, wt = lb$wt, 100 * post) |> group_by(pais, anio) |>
  summarise(across(all_of(clases), ~ weighted.mean(.x, wt)), .groups = "drop")
write.csv(tam, "output/clases_pais_anio.csv", row.names = FALSE)

# ---- Comparacion por bloques (modelos anidados): razon de verosimilitud y AIC
nulo <- ajusta(character(0), L, d)
filas <- list(); vars <- c(); prev <- nulo
for (b in names(bloques)) {
  vars <- c(vars, bloques[[b]]); m <- ajusta(vars, L, d)
  lr <- 2 * (m$ll - prev$ll); gl <- m$k - prev$k
  filas[[b]] <- data.frame(bloque = b, logLik = round(m$ll, 1), AIC = round(-2 * m$ll + 2 * m$k, 1),
                           LR = round(lr, 1), gl = gl, p = signif(pchisq(lr, gl, lower.tail = FALSE), 2),
                           R2_McFadden = round(1 - m$ll / nulo$ll, 3))
  prev <- m
}
tab_b <- do.call(rbind, filas); rownames(tab_b) <- NULL
cat("\nBloques anidados:\n"); print(tab_b)
write.csv(tab_b, "output/bloques_dos_pasos.csv", row.names = FALSE)
final <- prev
saveRDS(final, "output/modelo_final.rds")

res <- ame(final, d, contr)
cat("\nEfectos marginales promedio (puntos porcentuales, IC 95%):\n")
print(reshape(res, idvar = "contraste", timevar = "clase", direction = "wide"), row.names = FALSE)
write.csv(res, "output/ame_dos_pasos.csv", row.names = FALSE)
cat("\nTamano medio predicho de las clases:", round(100 * colMeans(probs(model.matrix(final$f, d), final$B)), 1), "\n")

# ---- H4: el efecto de no ubicarse se reduce con el interes (interaccion)
mi <- ajusta(c(todas, "ideo_cat:interes"), L, d)
lr <- 2 * (mi$ll - final$ll)
cat("\nInteraccion ideologia x interes  LR =", round(lr, 1), " gl =", mi$k - final$k,
    " p =", signif(pchisq(lr, mi$k - final$k, lower.tail = FALSE), 2), "\n")
ri <- do.call(rbind, lapply(c(0, 1), function(v) {
  dv <- d; dv$interes <- v
  cbind(interes = v, ame(mi, dv, list("No se ubica vs centro" = list(var = "ideo_cat", de = "Centro", a = "No se ubica")), 500))
}))
print(ri, row.names = FALSE); write.csv(ri, "output/ame_noubica_interes.csv", row.names = FALSE)

# ---- Robustez: modelo aparte con satisfaccion con la democracia (cercana a la VD)
ok2 <- !is.na(d$satisf)
ms <- ajusta(c(todas, "satisf"), L[ok2, ], d[ok2, ])
rs <- ame(ms, d[ok2, ], c(contr, list("Satisfaccion con la democracia (nada a muy)" = c01("satisf"))), 500)
cat("\nCon satisfaccion (N =", sum(ok2), "):\n")
print(reshape(rs, idvar = "contraste", timevar = "clase", direction = "wide"), row.names = FALSE)
write.csv(rs, "output/ame_satisf.csv", row.names = FALSE)
