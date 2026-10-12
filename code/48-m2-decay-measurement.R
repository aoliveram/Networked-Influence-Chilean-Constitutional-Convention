# =============================================================================
# 48-m2-decay-measurement.R  (reporte 7.1-D, aprobado 2026-10-11)
# Propagacion del ERROR DE MEDICION de theta a la familia OFICIAL de RQ2a
# (code/46: memoria decaida m = 1, 2, 3; reloj estricto: rezago t-1,
# innovacion decaida desde t+2). Mismo bootstrap parametrico que code/39:
#   1. ajuste dynIRT de la era 2/3 (identico a code/28 -> se verifica contra
#      data/processed/dynirt_regime_dostercios.csv);
#   2. B = 50 replicas: re-simular los votos desde el modelo ajustado,
#      re-estimar theta, reconstruir exposiciones y re-correr M1 y M2;
#   3. regla de Rubin: EE total = sqrt(EE muestral medio^2 + (1 + 1/B) var
#      entre replicas) -> z del lambda base con EE total.
# Cronometro: tiempo por etapa, por replica (medio) y total.
#
# Output: results/tables/M2_era23_family_measurement.csv
# =============================================================================

cat("=== 48-m2-decay-measurement.R ===\n")
suppressPackageStartupMessages({
  library(emIRT); library(jsonlite); library(plm); library(lmtest); library(parallel)
})
set.seed(42)
source("code/paths.R")
T0 <- Sys.time()
lap <- function(t) as.numeric(difftime(Sys.time(), t, units = "secs"))
B <- 50
CORES <- 8
W0 <- as.Date("2022-02-15"); W1 <- as.Date("2022-05-14")
MS <- c(1, 2, 3)
LAM <- setNames(0.1^(1 / MS), paste0("m", MS))

# ---------------- 1. ajuste dynIRT era 2/3 (como code/28 y code/39) ----------
t1 <- Sys.time()
inp <- readRDS(file.path(EMIRT_DIR, "emIRT_data_input.rds"))
meta <- readRDS(file.path(EMIRT_DIR, "emIRT_metadata.rds"))
orig <- readRDS(file.path(EMIRT_DIR, "emIRT_model_output.rds"))
N <- nrow(inp$rc)
vote_date <- meta$unique_dates[inp$bill.session + 1]
cols2 <- which(vote_date >= W0)
rc2 <- inp$rc[, cols2, drop = FALSE]
con_var <- apply(rc2, 2, function(v) min(sum(v == 1), sum(v == -1)) >= 2)
cols2 <- cols2[con_var]; rc2 <- rc2[, con_var, drop = FALSE]
fechas2 <- sort(unique(vote_date[cols2]))
Tk <- length(fechas2)
bs2 <- matrix(as.integer(match(vote_date[cols2], fechas2) - 1L), ncol = 1)
priors <- list(x.mu0 = matrix(0, N, 1), x.sigma0 = matrix(1, N, 1),
               beta.mu = matrix(0, 2, 1), beta.sigma = diag(25, 2),
               omega2 = matrix(0.025, N, 1))
priors$x.mu0[meta$idx_derecha] <- 2;  priors$x.sigma0[meta$idx_derecha] <- 0.05
priors$x.mu0[meta$idx_izquierda] <- -2; priors$x.sigma0[meta$idx_izquierda] <- 0.05
per_orig <- match(fechas2, meta$unique_dates)
starts0 <- list(alpha = orig$means$alpha[cols2, , drop = FALSE],
                beta = orig$means$beta[cols2, , drop = FALSE],
                x = orig$means$x[, per_orig, drop = FALSE])
dat2 <- list(rc = rc2, startlegis = matrix(0L, N, 1), endlegis = matrix(Tk - 1L, N, 1),
             bill.session = bs2, T = Tk)
fit2 <- dynIRT(.data = dat2, .starts = starts0, .priors = priors,
               .control = list(threads = 1, verbose = FALSE, thresh = 1e-6, maxit = 500))
cat(sprintf("  [%.1fs] dynIRT era 2/3: %d votaciones, %d periodos\n", lap(t1), ncol(rc2), Tk))

# ---------------- 2. redes decaidas (no dependen de theta: una sola vez) -----
t2 <- Sys.time()
panel <- read.csv(file.path(DATA_PROCESSED, "network_exposure_panel.csv"), stringsAsFactors = FALSE)
roster <- sort(unique(panel$legislator)); n <- length(roster)
ridx <- match(roster, meta$votantes)

# verificacion: el theta base reproduce el CSV oficial de code/28
reg2 <- read.csv(file.path(DATA_PROCESSED, "dynirt_regime_dostercios.csv"), stringsAsFactors = FALSE)
th_csv <- tapply(reg2$theta, list(reg2$legislator, reg2$date), mean)[roster, as.character(fechas2)]
dif <- max(abs(th_csv - fit2$means$x[ridx, , drop = FALSE]), na.rm = TRUE)
cat(sprintf("  verificacion theta base vs dynirt_regime_dostercios.csv: max |dif| = %.2e\n", dif))

expo <- function(W, th) { num <- W %*% ifelse(is.na(th), 0, th); den <- rowSums(W)
  out <- as.numeric(num) / den; out[den == 0] <- NA; out }
NETS <- list()          # por comision: lista de ondas {fecha, Wd[[m]]}
for (k in 1:7) {
  comm <- sprintf("C%d", k)
  waves <- fromJSON(file.path(DATA_PROCESSED, sprintf("C%d_dynamic_networks.json", k)), simplifyDataFrame = TRUE)
  wn <- names(waves)
  sub_p <- panel[panel$commission == comm, c("legislator", "step", "emirt_date")]
  fechas_onda <- sapply(seq_along(wn) - 1L, function(st) unique(sub_p$emirt_date[sub_p$step == st])[1])
  Wprev <- matrix(0, n, n)
  Wd <- lapply(LAM, function(l) matrix(0, n, n))
  ondas <- list()
  for (t in seq_along(wn)) {
    fecha <- as.Date(fechas_onda[t])
    ed <- waves[[wn[t]]]
    W <- matrix(0, n, n, dimnames = list(roster, roster))
    if (length(ed) && nrow(ed)) { W[cbind(ed$source, ed$target)] <- ed$weight; W[cbind(ed$target, ed$source)] <- ed$weight }
    dW <- W - Wprev; Wprev <- W
    for (j in seq_along(LAM)) Wd[[j]] <- LAM[j] * Wd[[j]] + dW
    if (is.na(fecha) || fecha < min(fechas2)) next
    ondas[[length(ondas) + 1]] <- list(step = t - 1L, fecha = fecha, Wd = Wd)
  }
  NETS[[comm]] <- ondas
}
per_of <- function(f) sapply(as.Date(f), function(x) max(which(fechas2 <= x)))
cat(sprintf("  [%.1fs] redes decaidas precalculadas (7 comisiones)\n", lap(t2)))

# ---------------- la familia (identica a code/46) como funcion de theta ------
family <- function(theta_mat) {
  # theta_mat: n x Tk (orden roster, periodos era 2/3)
  rows <- list()
  for (comm in names(NETS)) for (o in NETS[[comm]]) {
    th <- theta_mat[, max(which(fechas2 <= o$fecha))]
    r <- data.frame(legislator = roster, commission = comm, step = o$step,
                    fecha = as.character(o$fecha), theta_reg = th)
    for (j in seq_along(LAM)) r[[paste0("E_", names(LAM)[j])]] <- expo(o$Wd[[j]], th)
    rows[[length(rows) + 1]] <- r
  }
  df <- do.call(rbind, rows)
  df <- df[order(df$legislator, df$commission, df$step), ]
  df$key <- paste(df$legislator, df$commission)
  shift <- function(x, k) ave(x, df$key, FUN = function(z) {
    if (k > 0) c(tail(z, -k), rep(NA, k)) else if (k < 0) c(rep(NA, -k), head(z, k)) else z })
  df$theta_lag <- shift(df$theta_reg, -1)
  df$fecha_lag <- ave(df$fecha, df$key, FUN = function(x) c(NA, head(x, -1)))
  df$delta <- df$theta_reg - df$theta_lag
  for (mm in names(LAM)) df[[paste0("Elag_", mm)]] <- shift(df[[paste0("E_", mm)]], -1)
  for (mm in names(LAM)) {
    lam <- LAM[mm]; Ecol <- df[[paste0("E_", mm)]]; fa <- rep(NA_real_, nrow(df))
    for (idx in split(seq_len(nrow(df)), df$key)) {
      Tn <- length(idx); Ev <- Ecol[idx]
      for (t in seq_len(Tn)) {
        if (t + 2 > Tn) next
        us <- (t + 2):Tn; ev <- Ev[us]; okv <- !is.na(ev)
        if (!any(okv)) next
        wa <- lam^(us - (t + 2))
        fa[idx[t]] <- sum(wa[okv] * ev[okv]) / sum(wa[okv])
      }
    }
    df[[paste0("Ffut_", mm)]] <- fa
  }
  df <- df[as.Date(df$fecha) >= W0 & as.Date(df$fecha) <= W1, ]
  ok <- !is.na(df$delta) & !is.na(df$fecha_lag) & per_of(df$fecha) != per_of(df$fecha_lag)
  d <- df[ok, ]
  fit1 <- function(dd, f, tt) {
    dd <- dd[complete.cases(dd[, all.vars(f)]), ]
    m <- plm(f, data = pdata.frame(dd, index = "legislator"), model = "within")
    ct <- coeftest(m, vcov = vcovHC(m, method = "arellano", cluster = "group"))
    c(ct[tt, 1], ct[tt, 2])
  }
  out <- c()
  for (mm in names(LAM)) {
    lagv <- paste0("Elag_", mm); futv <- paste0("Ffut_", mm)
    m1 <- fit1(d, as.formula(paste("delta ~ theta_lag +", lagv, "+ factor(fecha)")), lagv)
    dd <- d[complete.cases(d[, c("delta", "theta_lag", lagv, futv)]), ]
    aux <- plm(as.formula(paste(futv, "~", lagv)), data = pdata.frame(dd, index = "legislator"), model = "within")
    dd$innovd <- as.numeric(residuals(aux))
    f2 <- as.formula(paste("delta ~ theta_lag +", lagv, "+ innovd + factor(fecha)"))
    dd2 <- dd[complete.cases(dd[, all.vars(f2)]), ]
    m <- plm(f2, data = pdata.frame(dd2, index = "legislator"), model = "within")
    ct <- coeftest(m, vcov = vcovHC(m, method = "arellano", cluster = "group"))
    out <- c(out, setNames(c(m1, ct[lagv, 1:2], ct["innovd", 1:2]),
                           paste0(mm, c("_M1_lam", "_M1_se", "_M2_lam", "_M2_se", "_M2_fut", "_M2_futse"))))
  }
  out
}

# ---------------- 3. base --------------------------------------------------
t3 <- Sys.time()
base <- family(fit2$means$x[ridx, , drop = FALSE])
cat(sprintf("  [%.1fs] familia base: M2 lambda m1/m2/m3 = %+.4f / %+.4f / %+.4f (oficial: 0.022/0.022/0.021)\n",
            lap(t3), base["m1_M2_lam"], base["m2_M2_lam"], base["m3_M2_lam"]))

# ---------------- 4. replicas de medicion ----------------------------------
alpha2 <- fit2$means$alpha[, 1]; beta2 <- fit2$means$beta[, 1]; X2 <- fit2$means$x
per2 <- bs2[, 1] + 1L
PRJ <- pnorm(matrix(alpha2, N, ncol(rc2), byrow = TRUE) +
             matrix(beta2, N, ncol(rc2), byrow = TRUE) * X2[, per2])
OBS <- rc2 != 0
one_rep <- function(b) {
  tb <- Sys.time()
  set.seed(3000 + b)
  rcs <- matrix(0L, N, ncol(rc2)); rcs[OBS] <- ifelse(runif(sum(OBS)) < PRJ[OBS], 1L, -1L)
  keep <- which(apply(rcs, 2, function(v) min(sum(v == 1), sum(v == -1)) >= 2))
  perk <- per2[keep]; fk <- sort(unique(perk))
  dat <- list(rc = rcs[, keep, drop = FALSE], startlegis = matrix(0L, N, 1),
              endlegis = matrix(length(fk) - 1L, N, 1),
              bill.session = matrix(as.integer(match(perk, fk) - 1L), ncol = 1), T = length(fk))
  st <- list(alpha = fit2$means$alpha[keep, , drop = FALSE],
             beta = fit2$means$beta[keep, , drop = FALSE], x = X2[, fk, drop = FALSE])
  f <- dynIRT(.data = dat, .starts = st, .priors = priors,
              .control = list(threads = 1, verbose = FALSE, thresh = 1e-6, maxit = 500))
  th <- matrix(NA_real_, N, Tk); th[, fk] <- f$means$x
  for (j in 2:Tk) if (all(is.na(th[, j]))) th[, j] <- th[, j - 1]     # LOCF
  out <- tryCatch(family(th[ridx, , drop = FALSE]), error = function(e) rep(NA_real_, length(base)))
  c(out, secs = lap(tb))
}
t4 <- Sys.time()
cat(sprintf("  Replicas de medicion (B = %d, %d cores)...\n", B, CORES))
reps <- mclapply(1:B, one_rep, mc.cores = CORES, mc.preschedule = FALSE)
R <- do.call(rbind, reps)
secs_rep <- R[, "secs"]; R <- R[, names(base), drop = FALSE]
R <- R[complete.cases(R), , drop = FALSE]
cat(sprintf("  [%.1fs] %d replicas validas | %.1f s por replica (media), en paralelo\n",
            lap(t4), nrow(R), mean(secs_rep)))

# ---------------- 5. Rubin --------------------------------------------------
rubin <- function(est, se_col, base_est) {
  base_est <- unname(base_est)
  vt <- mean(R[, se_col]^2) + (1 + 1 / nrow(R)) * var(R[, est])
  c(base = base_est, media_rep = mean(R[, est]), ee_muestral = sqrt(mean(R[, se_col]^2)),
    de_medicion = sd(R[, est]), ee_total = sqrt(vt), z_total = base_est / sqrt(vt),
    p_total = 2 * pnorm(-abs(base_est / sqrt(vt))))
}
res <- list()
for (mm in names(LAM)) for (q in list(c("M1_lam", "M1_se", "M1 lambda"),
                                      c("M2_lam", "M2_se", "M2 lambda"),
                                      c("M2_fut", "M2_futse", "M2 lambda_f (innovacion)"))) {
  e <- paste0(mm, "_", q[1]); s <- paste0(mm, "_", q[2])
  v <- rubin(e, s, base[e])
  res[[length(res) + 1]] <- data.frame(memoria = mm, parametro = q[3], t(round(v, 6)), B_validas = nrow(R))
}
tab <- do.call(rbind, res)
print(tab, row.names = FALSE)
write.csv(tab, file.path(RESULTS_TABLES, "M2_era23_family_measurement.csv"), row.names = FALSE)
cat(sprintf("--- Done: %.1f min en total (cronometro D) ---\n", lap(T0) / 60))
