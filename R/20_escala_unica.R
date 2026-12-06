# Revision (ronda 2): prueba de una sola escala (modelo estereotipo de Anderson, 1984).
# Restringe los predictores sustantivos a una dimension: eta_amb = FE_amb + phi * x'b, eta_ind = FE_ind + x'b.
# phi entre 0 y 1 = ambivalentes entre democratas e indiferentes. LR contra el multinomial libre,
# y luego se libera cada bloque de a uno para ver que predictores rompen la escala.
# Rscript R/20_escala_unica.R -> output/escala_unica.csv
source("R/dos_pasos_base.R")
X <- model.matrix(reformulate(todas), d); fe <- grepl("Intercept|pais_anio", colnames(X))
F <- X[, fe]; Z <- X[, !fe]; nf <- ncol(F); nz <- ncol(Z)
full <- readRDS("output/modelo_final.rds")
grupo <- sub("(Izquierda|Derecha|No se ubica|30-59|60[+])$", "", colnames(Z))
ajusta_est <- function(libres = character(0)) {
  li <- which(grupo %in% libres); nl <- length(li)
  nll <- function(p) {
    a1 <- p[1:nf]; a2 <- p[nf + 1:nf]; b <- p[2 * nf + 1:nz]; phi <- p[2 * nf + nz + 1]
    b1 <- phi * b; if (nl) b1[li] <- p[2 * nf + nz + 1 + 1:nl]
    eta <- cbind(0, F %*% a1 + Z %*% b1, F %*% a2 + Z %*% b)
    eta <- eta - apply(eta, 1, max); P <- exp(eta); P <- P / rowSums(P)
    -sum(log(rowSums(P * L)))
  }
  B <- full$B; st <- c(B[fe, 1], B[fe, 2], B[!fe, 2], 0.5, B[!fe, 1][li])
  o <- optim(st, nll, method = "BFGS", control = list(maxit = 10000, reltol = 1e-12))
  list(ll = -o$value, k = length(st), phi = o$par[2 * nf + nz + 1], b = o$par[2 * nf + 1:nz])
}
m0 <- ajusta_est()
lr <- 2 * (full$ll - m0$ll); df <- full$k - m0$k
cat(sprintf("Multinomial ll=%.1f k=%d | Estereotipo ll=%.1f k=%d | phi=%.2f | LR=%.1f df=%d p=%.3g\n",
            full$ll, full$k, m0$ll, m0$k, m0$phi, lr, df, pchisq(lr, df, lower.tail = FALSE)))
cat("BIC multinomial:", round(-2 * full$ll + full$k * log(nrow(d)), 1), " BIC estereotipo:", round(-2 * m0$ll + m0$k * log(nrow(d)), 1), "\n")
res <- data.frame(libera = "ninguno", ll = m0$ll, k = m0$k, phi = m0$phi, lr_vs_est = NA, p = NA)
for (g in unique(grupo)) {
  m <- ajusta_est(g); l <- 2 * (m$ll - m0$ll); dfg <- m$k - m0$k
  res <- rbind(res, data.frame(libera = g, ll = m$ll, k = m$k, phi = m$phi, lr_vs_est = l, p = pchisq(l, dfg, lower.tail = FALSE)))
}
print(res, digits = 3, row.names = FALSE)
write.csv(rbind(res, data.frame(libera = "multinomial libre", ll = full$ll, k = full$k, phi = NA, lr_vs_est = lr, p = pchisq(lr, df, lower.tail = FALSE))),
          "output/escala_unica.csv", row.names = FALSE)
