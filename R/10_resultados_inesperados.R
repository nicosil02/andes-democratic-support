# Diagnostico de dos resultados inesperados: clase subjetiva y avance contra la corrupcion.
# Se comparan sus AME en modelos que agregan bloques uno a uno (mismos casos que R/07).
source("R/dos_pasos_base.R")
cat("Correlaciones (Spearman):\n")
print(round(cor(d[, c("clase_s", "educacion", "corrupcion", "aprueba", "conf_repr", "economia", "interes")],
                method = "spearman"), 2))
c2 <- contr[c("Clase subjetiva (baja a alta)", "Avance contra corrupcion (nada a mucho)")]
esp <- list(
  "1 solo contexto"             = list(c("pais_anio", "clase_s"), c("pais_anio", "corrupcion")),
  "2 + recursos"                = list(c("pais_anio", bloques$Recursos), c("pais_anio", bloques$Recursos, "corrupcion")),
  "3 + involucramiento"         = list(c("pais_anio", bloques$Recursos, bloques$Involucramiento),
                                       c("pais_anio", bloques$Recursos, bloques$Involucramiento, "corrupcion")),
  "4 + desempeno, sin confianza ni aprobacion" = rep(list(c("pais_anio", bloques$Recursos, bloques$Involucramiento, bloques$Desempeno)), 2),
  "5 completo"                  = rep(list(todas), 2))
res <- do.call(rbind, lapply(names(esp), function(nm) {
  rbind(cbind(modelo = nm, ame(ajusta(esp[[nm]][[1]], L, d), d, c2[1], 300)),
        cbind(modelo = nm, ame(ajusta(esp[[nm]][[2]], L, d), d, c2[2], 300)))
}))
res <- res[order(res$contraste), ]
print(res, row.names = FALSE); write.csv(res, "output/inesperados.csv", row.names = FALSE)
