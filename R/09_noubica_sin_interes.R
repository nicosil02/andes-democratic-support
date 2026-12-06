# H4: efecto de no ubicarse antes y despues de controlar por interes (mismos casos que R/07).
source("R/dos_pasos_base.R")
base <- c("pais_anio", bloques$Recursos)
nu <- list("No se ubica vs centro" = list(var = "ideo_cat", de = "Centro", a = "No se ubica"))
r <- rbind(cbind(modelo = "sin interes", ame(ajusta(c(base, "ideo_cat"), L, d), d, nu, 500)),
           cbind(modelo = "con interes", ame(ajusta(c(base, "ideo_cat", "interes"), L, d), d, nu, 500)))
print(r, row.names = FALSE); write.csv(r, "output/ame_noubica_pasos.csv", row.names = FALSE)
