# Revision: coeficientes del paso 2 frente a democratas declarados, y contraste directo
# ambivalentes vs indiferentes (prueba de Wald). Las hipotesis se juzgan con estos contrastes;
# los AME (R/07) dan la magnitud. Ademas: LCA de 3 clases por pais (invarianza de los perfiles).
# Rscript R/16_coeficientes.R -> output/coeficientes.csv, output/coef_satisf.csv, output/perfil_pais.csv

source("R/dos_pasos_base.R")
suppressPackageStartupMessages(library(poLCA))
final <- readRDS("output/modelo_final.rds")

tabla_coef <- function(m) {
  B <- m$B; k <- nrow(B); se <- sqrt(diag(m$V))
  # diferencia ambivalente - indiferente y su varianza
  dif <- B[, 1] - B[, 2]
  vd <- sapply(1:k, function(i) m$V[i, i] + m$V[k + i, k + i] - 2 * m$V[i, k + i])
  z <- function(b, s) b / s
  r <- data.frame(var = rownames(B),
    amb_dem = B[, 1], se1 = se[1:k], ind_dem = B[, 2], se2 = se[k + 1:k], amb_ind = dif, se3 = sqrt(vd))
  r$p1 <- 2 * pnorm(-abs(r$amb_dem / r$se1)); r$p2 <- 2 * pnorm(-abs(r$ind_dem / r$se2)); r$p3 <- 2 * pnorm(-abs(r$amb_ind / r$se3))
  r[!grepl("pais_anio|Intercept", r$var), ]
}
tc <- tabla_coef(final)
print(tc, digits = 2)
write.csv(tc, "output/coeficientes.csv", row.names = FALSE)

ok2 <- !is.na(d$satisf)
ms <- ajusta(c(todas, "satisf"), L[ok2, ], d[ok2, ])
ts <- tabla_coef(ms); cat("\nCon satisfaccion:\n"); print(ts[ts$var %in% c("satisf", "economia", "conf_repr", "corrupcion"), ], digits = 2)
write.csv(ts, "output/coef_satisf.csv", row.names = FALSE)

# ---- LCA de 3 clases por pais: perfiles comparables?
f <- cbind(churchill, tolerancia, pref) ~ 1
pp <- do.call(rbind, lapply(sort(unique(lb$pais)), function(p) {
  x <- lb[lb$pais == p, ]
  fits <- lapply(1:15, function(s) { set.seed(s); poLCA(f, x, nclass = 3, maxiter = 5000, na.rm = FALSE, verbose = FALSE) })
  m <- fits[[which.max(sapply(fits, `[[`, "llik"))]]; pr <- m$probs
  dm <- which.max(pr$pref[, 1]); id <- which.max(pr$pref[, 3]); am <- setdiff(1:3, c(dm, id)); o <- c(dm, am, id)
  data.frame(pais = p, clase = clases, tamano = 100 * m$P[o],
    churchill_acuerdo = 100 * rowSums(pr$churchill[o, 1:2]), tolera_no_dem = 100 * rowSums(pr$tolerancia[o, 1:2]),
    extremos = 100 * (pr$churchill[o, 1] + pr$churchill[o, 4] + pr$tolerancia[o, 1] + pr$tolerancia[o, 4]) / 2,
    prefiere_dem = 100 * pr$pref[o, 1], da_lo_mismo = 100 * pr$pref[o, 3])
}))
print(pp, digits = 3); write.csv(pp, "output/perfil_pais.csv", row.names = FALSE)
