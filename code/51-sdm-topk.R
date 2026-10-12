# =============================================================================
# 51-sdm-topk.R  (revision critica IV-P.4, punto 6; aprobado 2026-10-11)
# Robustez del SDM a la definicion de la red: en vez de todos los
# co-firmantes (mediana ~96 vecinos), cada convencional conserva solo sus K
# lazos mas fuertes (con sus pesos), y la fila se re-normaliza. Si rho y los
# efectos de los co-firmantes dependen de la cola larga de lazos debiles,
# cambian con K; si viven en el nucleo de cada vecindario, se sostienen.
# Para las dos versiones de y (oficial con mega-iniciativas; principal sin).
#
# Output: results/tables/M3_sdm_topk.csv
# =============================================================================

cat("=== 51-sdm-topk.R ===\n")
suppressPackageStartupMessages({ library(spdep); library(spatialreg) })
set.seed(42)
source("code/paths.R")
source("code/lib_sdm.R")
invisible(set.ZeroPolicyOption(TRUE))
KS <- c(5, 10, 20, 40, Inf)

dataset <- read.csv(file.path(DATA_PROCESSED, "integrated_dataset.csv"), stringsAsFactors = FALSE)
nm_all <- dataset$nombre_armonizado
Y <- list(yAll = sdm_y(nm_all, sdm_articles()), y16 = sdm_y(nm_all, sdm_articles(max_signers = 16)))
S <- sdm_data(y_extra = Y)
d <- S$d; Wm <- S$Wm

topk <- function(K) {
  if (is.infinite(K)) W <- Wm else {
    W <- matrix(0, nrow(Wm), ncol(Wm), dimnames = dimnames(Wm))
    for (i in seq_len(nrow(Wm))) {
      js <- order(-Wm[i, ])[seq_len(min(K, sum(Wm[i, ] > 0)))]   # empates: orden de la matriz
      W[i, js] <- Wm[i, js]
    }
  }
  W / rowSums(W)                                                     # fila-normalizada (dirigida)
}

res <- list()
for (K in KS) {
  Wk <- topk(K); lw <- mat2listw(Wk, style = "W")
  for (yv in names(Y)) {
    f <- as.formula(paste(yv, "~", paste(XVARS, collapse = " + ")))
    fit <- lagsarlm(f, data = d, listw = lw, type = "mixed")
    s <- summary(fit)$Coef
    g <- "lag.dist_pivot"
    res[[length(res) + 1]] <- data.frame(
      K = if (is.infinite(K)) "todos" else K, y = yv,
      rho = unname(fit$rho), rho_se = unname(fit$rho.se),
      gamma_dist_pivot = s[g, 1], gamma_dist_pivot_p = s[g, 4],
      AIC = AIC(fit), n = nrow(d))
  }
  cat(sprintf("  K = %s listo\n", if (is.infinite(K)) "todos" else K))
}
tab <- do.call(rbind, res)
print(tab, row.names = FALSE, digits = 3)
write.csv(tab, file.path(RESULTS_TABLES, "M3_sdm_topk.csv"), row.names = FALSE)
cat("--- Done ---\n")
