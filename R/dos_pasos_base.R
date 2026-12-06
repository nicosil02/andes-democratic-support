# Base comun de R/07 y R/08: datos, verosimilitud del paso 2 y efectos marginales.
# Modelo de predictores en dos pasos (Bakk y Kuha, 2018).
# Paso 1: LCA de 3 clases (R/05_lca.R). Sus probabilidades de respuesta quedan fijas.
# Paso 2: logit multinomial sobre la clase LATENTE, maximizando
#   L_i = sum_s P(s | x_i; beta) * P(y_i | s),
# sin asignar a nadie a una clase, asi que no hay el sesgo de la asignacion modal.
# Errores estandar del Hessiano del paso 2 (ignoran la incertidumbre del paso 1, que con
# N = 12 mil es menor). Predictores ordinales reescalados a 0-1: el efecto es de minimo a maximo.

suppressPackageStartupMessages(library(dplyr))
set.seed(2026)
dir.create("output", showWarnings = FALSE)

lb <- readRDS("data/lb_andinos_3olas.rds")
lb <- lb[rowSums(!is.na(lb[, c("churchill", "tolerancia", "pref")])) > 0, ]
m3 <- readRDS("data/lca_3olas.rds")$modelos[[3]]
stopifnot(nrow(m3$posterior) == nrow(lb))

# Orden de clases por perfil: democratas, ambivalentes, indiferentes
dem <- which.max(m3$probs$pref[, 1]); ind <- which.max(m3$probs$pref[, 3]); amb <- setdiff(1:3, c(dem, ind))
ord <- c(dem, amb, ind); clases <- c("Democrata", "Ambivalente", "Indiferente")

# P(y_i | s) con las probabilidades fijas del paso 1 (un item perdido no aporta)
L <- sapply(ord, function(s) {
  p <- rep(1, nrow(lb))
  for (j in c("churchill", "tolerancia", "pref")) {
    v <- lb[[j]]; p <- p * ifelse(is.na(v), 1, m3$probs[[j]][s, v])
  }
  p
})

r01 <- function(x, k) (k - x) / (k - 1)   # invierte (1 = mejor) y lleva a 0-1
d <- lb |> mutate(
  economia = r01(economia, 5), progreso = r01(progreso, 3), corrupcion = r01(corrupcion, 4),
  interes = r01(interes, 4), satisf = r01(satisf, 4),
  across(starts_with("conf_"), ~ r01(.x, 4)),
  conf_repr = rowMeans(cbind(conf_cong, conf_part, conf_jud)),   # instituciones representativas
  educacion = (educacion - 1) / 6, clase_s = r01(clase, 5),
  aprueba = as.integer(aprobacion == 1), mujer = as.integer(sexo == 2),
  edad_g = cut(edad, c(15, 29, 59, Inf), labels = c("16-29", "30-59", "60+")),
  pais_anio = interaction(pais, anio, drop = TRUE))

alpha <- function(...) { x <- cbind(...); a <- ncol(x) / (ncol(x) - 1) * (1 - sum(apply(x, 2, var, na.rm = TRUE)) / var(rowSums(x), na.rm = TRUE)); round(a, 2) }
cat("Alfa de Cronbach instituciones representativas:", with(d, alpha(conf_cong, conf_part, conf_jud)), "\n")

bloques <- list(
  `Contexto (pais x ano)` = "pais_anio",
  Recursos        = c("educacion", "clase_s", "edad_g", "mujer"),
  Involucramiento = c("interes", "ideo_cat"),
  Desempeno       = c("economia", "progreso", "corrupcion"),
  Confianza       = "conf_repr",
  Gobierno        = "aprueba")
todas <- unlist(bloques, use.names = FALSE)
ok <- complete.cases(d[, todas])
d <- d[ok, ]; L <- L[ok, ]
cat("N =", nrow(d), "\n")

# ---- Paso 2: logit multinomial sobre la clase latente
probs <- function(X, B) { eta <- cbind(0, X %*% B); eta <- eta - apply(eta, 1, max); P <- exp(eta); P / rowSums(P) }
ajusta <- function(vars, L, d) {
  f <- if (length(vars)) reformulate(vars) else ~ 1
  X <- model.matrix(f, d); k <- ncol(X)
  nll <- function(b) { P <- probs(X, matrix(b, k)); -sum(log(rowSums(P * L))) }
  gr  <- function(b) { P <- probs(X, matrix(b, k)); W <- P * L; W <- W / rowSums(W); -as.vector(crossprod(X, (W - P)[, -1])) }
  o <- optim(rep(0, 2 * k), nll, gr, method = "BFGS", control = list(maxit = 5000, reltol = 1e-12))
  stopifnot(o$convergence == 0)
  H <- optimHess(o$par, nll, gr)
  list(f = f, B = matrix(o$par, k, dimnames = list(colnames(X), clases[-1])),
       V = solve(H), ll = -o$value, k = 2 * k)
}

# ---- Efectos marginales promedio (AME) con simulaciones de los coeficientes
ame <- function(m, d, contrastes, nsim = 1000) {
  draws <- MASS::mvrnorm(nsim, as.vector(m$B), m$V)
  k <- nrow(m$B)
  pr <- function(dd) { X <- model.matrix(m$f, dd); t(apply(draws, 1, function(b) colMeans(probs(X, matrix(b, k))))) }
  do.call(rbind, lapply(names(contrastes), function(nm) {
    c0 <- contrastes[[nm]]
    d0 <- d; d1 <- d; d0[[c0$var]] <- c0$de; d1[[c0$var]] <- c0$a
    if (is.factor(d[[c0$var]])) { d0[[c0$var]] <- factor(c0$de, levels(d[[c0$var]])); d1[[c0$var]] <- factor(c0$a, levels(d[[c0$var]])) }
    dif <- 100 * (pr(d1) - pr(d0))
    q <- apply(dif, 2, quantile, c(.5, .025, .975))
    data.frame(contraste = nm, clase = clases, AME = round(q[1, ], 1), li = round(q[2, ], 1), ls = round(q[3, ], 1))
  }))
}
c01 <- function(v) list(var = v, de = 0, a = 1)
contr <- list(
  "Educacion (min a max)" = c01("educacion"), "Clase subjetiva (baja a alta)" = c01("clase_s"),
  "Edad 30-59 vs 16-29" = list(var = "edad_g", de = "16-29", a = "30-59"),
  "Edad 60+ vs 16-29" = list(var = "edad_g", de = "16-29", a = "60+"),
  "Mujer" = c01("mujer"), "Interes en la politica (nada a muy)" = c01("interes"),
  "Izquierda vs centro" = list(var = "ideo_cat", de = "Centro", a = "Izquierda"),
  "Derecha vs centro" = list(var = "ideo_cat", de = "Centro", a = "Derecha"),
  "No se ubica vs centro" = list(var = "ideo_cat", de = "Centro", a = "No se ubica"),
  "Economia (muy mala a muy buena)" = c01("economia"), "Progreso (retroceso a progresa)" = c01("progreso"),
  "Avance contra corrupcion (nada a mucho)" = c01("corrupcion"),
  "Confianza inst. representativas (min a max)" = c01("conf_repr"), "Aprueba al presidente" = c01("aprueba"))
