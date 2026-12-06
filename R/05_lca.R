# Clases latentes de actitudes hacia la democracia, 2020-2024.
# Indicadores con sus categorias originales: churchilliano (1-4), tolerancia a gobierno
# no democratico (1-4) y preferencia por la democracia (1-3). 48 combinaciones de respuesta:
# el modelo de k clases tiene 9k-1 parametros, asi que hasta 5 clases esta identificado.
# Casos con algun indicador perdido se usan igual (na.rm = FALSE): poLCA estima con la
# informacion disponible.

suppressPackageStartupMessages({ library(dplyr); library(poLCA) })
lb <- readRDS("data/lb_andinos_3olas.rds")
lb <- lb[rowSums(!is.na(lb[, c("churchill", "tolerancia", "pref")])) > 0, ]
f <- cbind(churchill, tolerancia, pref) ~ 1

entropia <- function(m) {
  p <- pmax(m$posterior, 1e-12)
  1 - sum(-p * log(p)) / (nrow(p) * log(ncol(p)))
}
ajusta <- function(k, reps = 30) {
  fits <- lapply(seq_len(reps), function(s) { set.seed(s); poLCA(f, lb, nclass = k, maxiter = 5000, na.rm = FALSE, verbose = FALSE) })
  ll <- sapply(fits, `[[`, "llik")
  best <- fits[[which.max(ll)]]
  # Estabilidad: cuantos arranques llegan al mejor maximo (si son pocos, la solucion es fragil)
  best$replicado <- sum(abs(ll - max(ll)) < 0.01)
  best
}
modelos <- lapply(1:5, ajusta)

n <- nrow(lb)
tabla <- do.call(rbind, lapply(modelos, function(m) data.frame(
  clases = length(m$P), npar = m$npar, gl_resid = m$resid.df,
  logLik = round(m$llik, 2), BIC = round(m$bic, 2), aBIC = round(-2 * m$llik + m$npar * log((n + 2) / 24), 2),
  entropia = if (length(m$P) > 1) round(entropia(m), 3) else NA,
  clase_min = round(min(m$P), 3), mejor_max_replicado = paste0(m$replicado, "/30"))))
cat("N =", n, "\n"); print(tabla)

# Perfiles de 3 y 4 clases, en lenguaje de la tesis: % de acuerdo y % por opcion
perfil <- function(m) {
  pr <- m$probs
  data.frame(
    clase = seq_along(m$P), tamano = round(100 * m$P, 1),
    churchill_acuerdo = round(100 * rowSums(pr$churchill[, 1:2]), 1),
    tolera_gob_no_dem = round(100 * rowSums(pr$tolerancia[, 1:2]), 1),
    prefiere_democ    = round(100 * pr$pref[, 1], 1),
    autorit_a_veces   = round(100 * pr$pref[, 2], 1),
    da_lo_mismo       = round(100 * pr$pref[, 3], 1))
}
for (k in 3:4) { cat("\nPerfil", k, "clases\n"); print(perfil(modelos[[k]])) }
saveRDS(list(modelos = modelos, ajuste = tabla, n = n), "data/lca_3olas.rds")
