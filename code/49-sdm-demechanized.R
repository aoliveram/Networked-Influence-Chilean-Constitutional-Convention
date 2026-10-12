# =============================================================================
# 49-sdm-demechanized.R  (reporte 7.1-A; diseño aprobado por el autor 2026-10-11)
# ¿Cuanto del rho = 0.89 del SDM es contabilidad? Si i y j co-firman un
# articulo, su destino entra en y_i y en y_j: parte de la correlacion
# y ~ Wy es el mismo articulo contado dos veces.
#
# Diseño:
#   - Exito principal y_i: retencion media de los articulos de i en
#     iniciativas de <= 16 firmantes (sin mega-iniciativas; mismo universo que W).
#   - Rezago INGENUO: (Wy)_i.  Rezago LIMPIO: cada vecino j aporta su
#     retencion media SOLO en los articulos que i no firmo (lib_sdm.R).
#   - Estimador comun para la comparacion justa: 2SLS con X, WX como
#     exogenas e instrumentos excluidos W^2 X (Kelejian-Prucha); EE HC1.
#     El ML (lagsarlm) del SDM se reporta como puente al numero oficial.
#   - Robusteces (de la exploracion previa): (a) retencion descontada por la
#     media de la comision del articulo; (b) y con las mega-iniciativas
#     (= y del SDM oficial).
#   - Diagnostico: el modelo sin el cuartil superior de fraccion mecanica
#     (los convencionales cuyo Wy depende mas de ganadores compartidos).
#
# Output: results/tables/M3_sdm_demechanized.csv
# =============================================================================

cat("=== 49-sdm-demechanized.R ===\n")
suppressPackageStartupMessages({ library(spdep); library(spatialreg) })
set.seed(42)
source("code/paths.R")
source("code/lib_sdm.R")
T0 <- Sys.time()

# ---------------- datos ------------------------------------------------------
art16 <- sdm_articles(max_signers = 16)
artAll <- sdm_articles()
cat(sprintf("  articulos con autor: %d en total, %d en iniciativas <= 16 firmantes\n", artAll$n, art16$n))
cm <- tapply(art16$r, art16$comm, mean)
r_dm <- art16$r - cm[art16$comm]                      # retencion descontada por comision

dataset <- read.csv(file.path(DATA_PROCESSED, "integrated_dataset.csv"), stringsAsFactors = FALSE)
nm_all <- dataset$nombre_armonizado
Y <- list(y16 = sdm_y(nm_all, art16), y16_dm = sdm_y(nm_all, art16, r_dm),
          yAll = sdm_y(nm_all, artAll))
stopifnot(max(abs(Y$yAll - dataset$retention_all), na.rm = TRUE) < 1e-12)   # = retention_all
S <- sdm_data(y_extra = Y)
d <- S$d; nms <- d$nombre_armonizado; n <- S$n; Wn <- S$Wn
cat(sprintf("  muestra SDM: n = %d (oficial: 154 con degree > 0 y covariables completas)\n", n))

X <- as.matrix(d[, XVARS]); WX <- Wn %*% X; W2X <- Wn %*% WX
colnames(WX) <- paste0("lag.", XVARS); colnames(W2X) <- paste0("lag2.", XVARS)

lags <- list(
  y16    = list(naive = as.numeric(Wn %*% d$y16),
                clean = sdm_clean_lag(nms, S$Wm, art16)),
  y16_dm = list(naive = as.numeric(Wn %*% d$y16_dm),
                clean = sdm_clean_lag(nms, S$Wm, art16, r_dm)),
  yAll   = list(naive = as.numeric(Wn %*% d$yAll),
                clean = sdm_clean_lag(nms, S$Wm, artAll)))
cat(sprintf("  pares dirigidos sin articulos fuera de i (excluidos del rezago limpio): %d\n",
            attr(lags$y16$clean, "pares_vacios")))

# ---------------- 2SLS -------------------------------------------------------
tsls <- function(y, lagv, rows = seq_len(n)) {
  y <- y[rows]; lagv <- lagv[rows]
  Xe <- cbind(1, X[rows, ], WX[rows, ])                          # exogenas
  D <- cbind(lag = lagv, Xe)
  Z <- cbind(Xe, W2X[rows, ])
  qz <- qr(Z); Z <- Z[, qz$pivot[seq_len(qz$rank)], drop = FALSE]
  qd <- qr(D); D <- D[, sort(qd$pivot[seq_len(qd$rank)]), drop = FALSE]
  stopifnot(colnames(D)[1] == "lag")
  Dh <- qr.fitted(qr(Z), D)
  bread <- solve(crossprod(Dh))
  b <- bread %*% crossprod(Dh, y)
  e <- as.numeric(y - D %*% b)
  k <- ncol(D); nn <- length(y)
  V <- bread %*% crossprod(Dh * e) %*% bread * nn / (nn - k)
  # F de primera etapa de los instrumentos excluidos sobre el rezago
  rss_f <- sum(lm.fit(Z, lagv)$residuals^2)
  qx <- qr(Xe); Xr <- Xe[, qx$pivot[seq_len(qx$rank)], drop = FALSE]
  rss_r <- sum(lm.fit(Xr, lagv)$residuals^2)
  q <- ncol(Z) - ncol(Xr)
  Fs <- ((rss_r - rss_f) / q) / (rss_f / (nn - ncol(Z)))
  rho <- unname(b[1]); se <- unname(sqrt(V[1, 1]))
  c(rho = rho, se = se, p = 2 * pnorm(-abs(rho / se)), n = nn, F_primera_etapa = unname(Fs))
}

ml_sdm <- function(yname) {
  f <- as.formula(paste(yname, "~", paste(XVARS, collapse = " + ")))
  fit <- lagsarlm(f, data = d, listw = mat2listw(Wn, style = "W"), type = "mixed")
  rho <- unname(fit$rho); se <- unname(fit$rho.se)
  c(rho = rho, se = se, p = 2 * pnorm(-abs(rho / se)), n = n, F_primera_etapa = NA)
}
invisible(set.ZeroPolicyOption(TRUE))

res <- list(); add <- function(spec, yv, lagtype, est, v)
  res[[length(res) + 1]] <<- data.frame(especificacion = spec, y = yv, rezago = lagtype,
                                        estimador = est, t(round(v, 5)))

# puente al numero oficial
add("puente", "yAll (= oficial, con mega-iniciativas)", "ingenuo", "ML (lagsarlm)", ml_sdm("yAll"))
add("puente", "y16 (sin mega-iniciativas)", "ingenuo", "ML (lagsarlm)", ml_sdm("y16"))
# principal
add("principal", "y16", "ingenuo", "2SLS", tsls(d$y16, lags$y16$naive))
add("principal", "y16", "limpio", "2SLS", tsls(d$y16, lags$y16$clean))
# robusteces
add("rob. (a) descontado por comision", "y16_dm", "ingenuo", "2SLS", tsls(d$y16_dm, lags$y16_dm$naive))
add("rob. (a) descontado por comision", "y16_dm", "limpio", "2SLS", tsls(d$y16_dm, lags$y16_dm$clean))
add("rob. (b) con mega-iniciativas", "yAll", "ingenuo", "2SLS", tsls(d$yAll, lags$yAll$naive))
add("rob. (b) con mega-iniciativas", "yAll", "limpio", "2SLS", tsls(d$yAll, lags$yAll$clean))

# diagnostico: sin el cuartil superior de fraccion mecanica
mech <- sdm_mech_fraction(nms, Wn, art16, d$y16)
low <- which(!is.na(mech) & mech <= quantile(mech, .75, na.rm = TRUE))
cat(sprintf("  fraccion mecanica de Wy (y16): mediana %.2f, p75 %.2f, p90 %.2f\n",
            median(mech, na.rm = TRUE), quantile(mech, .75, na.rm = TRUE), quantile(mech, .9, na.rm = TRUE)))
add("diag. sin cuartil mecanico superior", "y16", "ingenuo", "2SLS", tsls(d$y16, lags$y16$naive, low))
add("diag. sin cuartil mecanico superior", "y16", "limpio", "2SLS", tsls(d$y16, lags$y16$clean, low))

tab <- do.call(rbind, res)
print(tab, row.names = FALSE)
write.csv(tab, file.path(RESULTS_TABLES, "M3_sdm_demechanized.csv"), row.names = FALSE)

# ---------------- diagnostico del estimador (agregado 2026-10-11, post-corrida)
# La primera corrida dio rho 2SLS ingenuo = 4.85 (fuera del espacio |rho| < 1,
# vs ML 0.878 con los mismos datos). Diagnostico: con W densa los
# instrumentos W^2 X son casi colineales con las exogenas [X, WX]; sin el
# jacobiano del ML nada acota rho. -> la comparacion 2SLS no es legible.
r2_w2x <- sapply(seq_along(XVARS), function(j) summary(lm(W2X[, j] ~ X + WX))$r.squared)
ols_lag <- function(lagv, withWX = TRUE) {
  m <- if (withWX) lm(d$y16 ~ lagv + X + WX) else lm(d$y16 ~ lagv + X); unname(coef(m)[2]) }
diag <- data.frame(
  cantidad = c("R2 mediano de W2X sobre [X, WX]", "R2 minimo de W2X sobre [X, WX]",
               "vecinos por convencional (mediana)", "sd(y16)", "sd(Wy16)",
               "cor(rezago ingenuo, rezago limpio)",
               "OLS SDM: coef. rezago ingenuo", "OLS SDM: coef. rezago limpio",
               "OLS SAR (sin WX): coef. rezago ingenuo", "OLS SAR (sin WX): coef. rezago limpio"),
  valor = c(median(r2_w2x), min(r2_w2x), median(rowSums(S$Wm > 0)), sd(d$y16), sd(lags$y16$naive),
            cor(lags$y16$naive, lags$y16$clean),
            ols_lag(lags$y16$naive), ols_lag(lags$y16$clean),
            ols_lag(lags$y16$naive, FALSE), ols_lag(lags$y16$clean, FALSE)))
print(diag, row.names = FALSE, digits = 3)
write.csv(diag, file.path(RESULTS_TABLES, "M3_sdm_demechanized_diag.csv"), row.names = FALSE)
cat(sprintf("--- Done (%.1f s) ---\n", as.numeric(difftime(Sys.time(), T0, units = "secs"))))
