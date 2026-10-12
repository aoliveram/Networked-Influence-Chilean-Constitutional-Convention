# =============================================================================
# 50-sdm-katz-bonacich.R  (reporte 7.1-C; revision critica IV-P.6)
# Puente teorico Battaglini et al. (2020): en el juego de esfuerzo, el
# esfuerzo de equilibrio es la centralidad de Katz-Bonacich PONDERADA por la
# efectividad individual: b = (I - rho W)^{-1} a. En el SDM
#   y = rho W y + alpha + X beta + W X gamma + e,
# a_i = alpha + X_i beta + (WX)_i gamma es la efectividad "propia" (sin
# multiplicador de red) y b = (I - rho W)^{-1} a es la efectividad de
# EQUILIBRIO (= el valor ajustado del SDM).
# Nota: con W normalizada por filas, la KB SIN ponderar, (I - rho W)^{-1} 1,
# es constante = 1/(1 - rho) para todos: lo informativo es la ponderada.
#
# Se calcula para las dos versiones de y del SDM (oficial, con mega-
# iniciativas; y principal post-Manchester, sin ellas). La lectura como
# "equilibrio" queda condicionada a los resultados de 49 (des-mecanizado) y
# del instrumento (7.1-B).
#
# Output: results/tables/M3_katz_bonacich.csv          (por convencional)
#         results/tables/M3_katz_bonacich_summary.csv  (correlaciones)
# =============================================================================

cat("=== 50-sdm-katz-bonacich.R ===\n")
suppressPackageStartupMessages({ library(spdep); library(spatialreg) })
set.seed(42)
source("code/paths.R")
source("code/lib_sdm.R")
invisible(set.ZeroPolicyOption(TRUE))

dataset <- read.csv(file.path(DATA_PROCESSED, "integrated_dataset.csv"), stringsAsFactors = FALSE)
nm_all <- dataset$nombre_armonizado
Y <- list(yAll = sdm_y(nm_all, sdm_articles()), y16 = sdm_y(nm_all, sdm_articles(max_signers = 16)))
S <- sdm_data(y_extra = Y)
d <- S$d; n <- S$n; Wn <- S$Wn; In <- diag(n)

out <- data.frame(nombre_armonizado = d$nombre_armonizado)
summ <- list()
for (yv in names(Y)) {
  f <- as.formula(paste(yv, "~", paste(XVARS, collapse = " + ")))
  fit <- lagsarlm(f, data = d, listw = mat2listw(Wn, style = "W"), type = "mixed")
  co <- coef(fit); rho <- unname(fit$rho)
  X <- as.matrix(d[, XVARS]); WX <- Wn %*% X
  a <- as.numeric(co["(Intercept)"] + X %*% co[XVARS] + WX %*% co[paste0("lag.", XVARS)])
  b <- as.numeric(solve(In - rho * Wn, a))
  yobs <- d[[yv]]
  out[[paste0("a_propia_", yv)]] <- a
  out[[paste0("b_equilibrio_", yv)]] <- b
  out[[paste0("multiplicador_", yv)]] <- b - a
  out[[paste0("rank_b_", yv)]] <- rank(-b, ties.method = "min")
  out[[paste0("y_obs_", yv)]] <- yobs
  summ[[yv]] <- data.frame(y = yv, rho = rho, n = n,
    cor_b_y = cor(b, yobs), spearman_b_y = cor(b, yobs, method = "spearman"),
    cor_a_y = cor(a, yobs), cor_a_b = cor(a, b),
    share_var_b_desde_red = var(b - a) / var(b))
  cat(sprintf("  %s: rho = %.3f | cor(b, y) = %.3f (Spearman %.3f) | cor(a, y) = %.3f | cor(a, b) = %.3f\n",
              yv, rho, cor(b, yobs), cor(b, yobs, method = "spearman"), cor(a, yobs), cor(a, b)))
  top <- head(out[order(-b), c("nombre_armonizado", paste0("b_equilibrio_", yv), paste0("y_obs_", yv))], 10)
  cat("  Top 10 por efectividad de equilibrio:\n"); print(top, row.names = FALSE, digits = 3)
}
write.csv(out, file.path(RESULTS_TABLES, "M3_katz_bonacich.csv"), row.names = FALSE)
write.csv(do.call(rbind, summ), file.path(RESULTS_TABLES, "M3_katz_bonacich_summary.csv"), row.names = FALSE)
cat("--- Done ---\n")
