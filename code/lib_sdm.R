# =============================================================================
# lib_sdm.R — piezas compartidas por los analisis post-Manchester del SDM
# (code/49 rho des-mecanizado, code/50 Katz-Bonacich, code/51 W top-K).
# Reproduce la muestra, las covariables y la red del SDM oficial (code/35).
#
# Exito y_i = media de la retencion TF-IDF (sim_tfidf) de los articulos de i
# (reconstruye exacto retention_all de integrated_dataset.csv). Decision del
# autor 2026-10-11: la version principal EXCLUYE los articulos de las
# mega-iniciativas (> 16 firmantes, regla D8), para que y y W usen el mismo
# universo de iniciativas; la version con ellas (= SDM oficial) queda como
# puente.
# =============================================================================

XVARS <- c("n_iniciativas", "degree", "betweenness", "es_abogado",
           "experiencia_previa_institucional", "es_mujer", "edad_al_asumir",
           "grado_academico_nivel", "theta_mean", "theta_sd", "ego_heterophily",
           "dist_pivot")

# --- articulos: retencion, comision y autores (indices de articulo por persona)
sdm_articles <- function(max_signers = Inf) {
  a <- read.csv(file.path(DATA_PROCESSED, "article_similarity_scores.csv"), stringsAsFactors = FALSE)
  a <- a[a$authors != "" & a$n_authors <= max_signers, ]
  au <- strsplit(a$authors, "; ", fixed = TRUE)
  idx <- split(rep(seq_len(nrow(a)), lengths(au)), unlist(au))
  list(r = a$sim_tfidf, comm = a$commission, by_person = idx, n = nrow(a))
}

# --- y_i = media de r sobre los articulos de i
sdm_y <- function(names, art, r = art$r) {
  sapply(names, function(nm) { k <- art$by_person[[nm]]; if (length(k)) mean(r[k]) else NA_real_ })
}

# --- datos del SDM oficial: muestra 'complete', covariables, W cruda y normalizada
sdm_data <- function(y_extra = NULL) {
  dataset <- read.csv(file.path(DATA_PROCESSED, "integrated_dataset.csv"), stringsAsFactors = FALSE)
  edges <- read.csv(file.path(DATA_PROCESSED, "genesis_network_initiative.csv"), stringsAsFactors = FALSE)
  ip2d <- read.csv(file.path(DATA_PROCESSED, "ideal_points_2d_firstmonth.csv"), stringsAsFactors = FALSE)
  registry <- read.csv(file.path(DATA_PROCESSED, "initiative_registry.csv"), stringsAsFactors = FALSE)
  registry <- registry[registry$n_firmantes >= 2 & registry$n_firmantes <= 16, ]
  firmas <- table(unlist(strsplit(registry$firmantes, "; ", fixed = TRUE)))
  dataset$n_iniciativas <- as.integer(firmas[dataset$nombre_armonizado])
  dataset$n_iniciativas[is.na(dataset$n_iniciativas)] <- 0
  dataset$theta1_fm <- ip2d$theta1_fm[match(dataset$nombre_armonizado, ip2d$nombre_armonizado)]
  pivot <- sort(ip2d$theta1_fm)[103]
  dataset$dist_pivot <- abs(dataset$theta1_fm - pivot)
  if (!is.null(y_extra)) for (v in names(y_extra)) dataset[[v]] <- y_extra[[v]][dataset$nombre_armonizado]
  need <- c("retention_all", XVARS, names(y_extra))
  complete <- dataset[complete.cases(dataset[, need]) & dataset$degree > 0, ]
  n <- nrow(complete)
  Wm <- matrix(0, n, n, dimnames = list(complete$nombre_armonizado, complete$nombre_armonizado))
  for (i in seq_len(nrow(edges))) {
    s <- edges$source[i]; t <- edges$target[i]
    if (s %in% rownames(Wm) && t %in% rownames(Wm)) { Wm[s, t] <- edges$weight[i]; Wm[t, s] <- edges$weight[i] }
  }
  rs <- rowSums(Wm); rs[rs == 0] <- 1
  list(d = complete, Wm = Wm, Wn = Wm / rs, n = n)
}

# --- rezago LIMPIO: cada vecino j aporta su retencion media SOLO en los
#     articulos que i no firmo; vecinos sin articulos fuera de i se excluyen
#     y los pesos se renormalizan.
sdm_clean_lag <- function(names, Wm, art, r = art$r) {
  out <- numeric(length(names)); n_vacios <- 0L
  for (i in seq_along(names)) {
    Ai <- art$by_person[[names[i]]]
    js <- which(Wm[i, ] > 0); num <- 0; den <- 0
    for (j in js) {
      rest <- setdiff(art$by_person[[names[j]]], Ai)
      if (length(rest)) { num <- num + Wm[i, j] * mean(r[rest]); den <- den + Wm[i, j] }
      else n_vacios <- n_vacios + 1L
    }
    out[i] <- if (den > 0) num / den else NA_real_
  }
  attr(out, "pares_vacios") <- n_vacios
  out
}

# --- fraccion MECANICA de Wy_i: la parte del promedio de los vecinos que
#     viene de articulos que i tambien firmo
sdm_mech_fraction <- function(names, Wn, art, y, r = art$r) {
  sapply(seq_along(names), function(i) {
    Ai <- art$by_person[[names[i]]]; js <- which(Wn[i, ] > 0); m <- 0
    for (j in js) {
      Aj <- art$by_person[[names[j]]]; sh <- intersect(Ai, Aj)
      if (length(sh)) m <- m + Wn[i, j] * sum(r[sh]) / length(Aj)
    }
    wy <- sum(Wn[i, js] * y[js]); if (wy > 0) m / wy else NA_real_
  })
}
