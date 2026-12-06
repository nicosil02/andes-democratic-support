# Revision (ronda 2): estilo de respuesta. Los ambivalentes evitan las categorias extremas; si eso
# bastara para producir el efecto de la economia y de la corrupcion, el efecto estaria solo en la
# categoria extrema. Se reestima con esas variables como categorias (ref. la mas negativa).
# Rscript R/17_estilo_respuesta.R -> output/coef_categorias.csv
source("R/dos_pasos_base.R")
d$economia_c <- factor(round(d$economia * 4)); d$corrupcion_c <- factor(round(d$corrupcion * 3))
v <- c(setdiff(todas, c("economia", "corrupcion")), "economia_c", "corrupcion_c")
m <- ajusta(v, L, d); k <- nrow(m$B); se <- sqrt(diag(m$V))
r <- data.frame(var = rownames(m$B), amb = exp(m$B[, 1]), amb_li = exp(m$B[, 1] - 1.96 * se[1:k]), amb_ls = exp(m$B[, 1] + 1.96 * se[1:k]),
  ind = exp(m$B[, 2]), ind_li = exp(m$B[, 2] - 1.96 * se[k + 1:k]), ind_ls = exp(m$B[, 2] + 1.96 * se[k + 1:k]))
r <- r[grepl("_c", r$var), ]; print(r, digits = 2); print(table(d$economia_c)); print(table(d$corrupcion_c))
write.csv(r, "output/coef_categorias.csv", row.names = FALSE)
