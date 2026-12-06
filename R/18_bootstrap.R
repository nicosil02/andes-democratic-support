# Revision (ronda 2): bootstrap en dos pasos. Remuestrea encuestados dentro de cada pais-ano,
# reestima el LCA de 3 clases (arranca en la solucion original) y el paso 2, de modo que los
# intervalos incluyen la incertidumbre del primer paso (Bakk y Kuha, 2018).
# Rscript R/18_bootstrap.R -> output/bootstrap_coef.csv
source("R/dos_pasos_base.R")
suppressPackageStartupMessages(library(poLCA))
final <- readRDS("output/modelo_final.rds")
lb0 <- readRDS("data/lb_andinos_3olas.rds"); lb0 <- lb0[rowSums(!is.na(lb0[, c("churchill", "tolerancia", "pref")])) > 0, ]
d0 <- d; okidx <- which(ok)                         # filas de lb que entran al paso 2
f <- cbind(churchill, tolerancia, pref) ~ 1
estr <- split(seq_len(nrow(lb0)), interaction(lb0$pais, lb0$anio, drop = TRUE))
B <- 200; set.seed(2027); res <- list()
for (b in seq_len(B)) {
  idx <- unlist(lapply(estr, function(i) i[sample.int(length(i), replace = TRUE)]), use.names = FALSE)
  x <- lb0[idx, ]
  m <- tryCatch(poLCA(f, x, nclass = 3, maxiter = 2000, na.rm = FALSE, verbose = FALSE, probs.start = m3$probs), error = function(e) NULL)
  if (is.null(m)) next
  dm <- which.max(m$probs$pref[, 1]); id <- which.max(m$probs$pref[, 3]); am <- setdiff(1:3, c(dm, id))
  if (length(am) != 1) next
  o <- c(dm, am, id)
  Lb <- sapply(o, function(s) { p <- rep(1, nrow(x)); for (j in c("churchill", "tolerancia", "pref")) { v <- x[[j]]; p <- p * ifelse(is.na(v), 1, m$probs[[j]][s, v]) }; p })
  pos <- match(idx, okidx); keep <- !is.na(pos)    # encuestados con predictores completos
  db <- d0[pos[keep], ]; Lb <- Lb[keep, ]
  mb <- tryCatch(ajusta(todas, Lb, db), error = function(e) NULL)
  if (is.null(mb)) next
  res[[length(res) + 1]] <- as.vector(mb$B)
  if (b %% 20 == 0) cat("rep", b, format(Sys.time()), "\n")
}
M <- do.call(rbind, res); k <- nrow(final$B); nm <- rownames(final$B)
q <- function(j) apply(M[, j, drop = FALSE], 2, quantile, c(.025, .975))
out <- data.frame(var = nm, amb_dem = final$B[, 1], amb_li = q(1:k)[1, ], amb_ls = q(1:k)[2, ],
  ind_dem = final$B[, 2], ind_li = q(k + 1:k)[1, ], ind_ls = q(k + 1:k)[2, ],
  se_amb_boot = apply(M[, 1:k], 2, sd), se_ind_boot = apply(M[, k + 1:k], 2, sd),
  se_amb_hess = sqrt(diag(final$V))[1:k], se_ind_hess = sqrt(diag(final$V))[k + 1:k],
  dif_li = apply(M[, 1:k] - M[, k + 1:k], 2, quantile, .025), dif_ls = apply(M[, 1:k] - M[, k + 1:k], 2, quantile, .975))
out <- out[!grepl("pais_anio|Intercept", out$var), ]
cat("Replicas validas:", nrow(M), "\n"); print(transform(out[, -1], row.names = out$var), digits = 2)
write.csv(out, "output/bootstrap_coef.csv", row.names = FALSE)
