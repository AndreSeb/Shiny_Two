# =============================================================================
# Étape 1 — Théorie classique des tests (TCT)
# =============================================================================

alpha_cronbach <- function(m) {
  m <- m[, apply(m, 2, function(x) stats::var(x, na.rm = TRUE) > 0), drop = FALSE]
  if (ncol(m) < 2) return(NA_real_)
  cv <- stats::cov(m, use = "pairwise.complete.obs")
  k <- ncol(m)
  k / (k - 1) * (1 - sum(diag(cv)) / sum(cv))
}

#' Tableau TCT par CE et bilan.
analyse_tct <- function(mat, competences, K, seuils) {
  ce <- colnames(mat)
  total <- rowSums(mat, na.rm = TRUE)
  a_glob <- alpha_cronbach(mat)
  tab <- data.frame(
    CE = ce,
    Compétence = unname(competences[ce]),
    n = colSums(!is.na(mat)),
    Moyenne = colMeans(mat, na.rm = TRUE),
    `Écart-type` = apply(mat, 2, stats::sd, na.rm = TRUE),
    Difficulté = colMeans(mat, na.rm = TRUE) / (K - 1),
    `r item-reste` = sapply(seq_along(ce), function(j) {
      reste <- total - ifelse(is.na(mat[, j]), 0, mat[, j])
      if (stats::sd(mat[, j], na.rm = TRUE) %in% c(0, NA)) return(NA_real_)
      suppressWarnings(stats::cor(mat[, j], reste, use = "pairwise.complete.obs"))
    }),
    `Alpha si retiré` = sapply(seq_along(ce), function(j) alpha_cronbach(mat[, -j, drop = FALSE])),
    check.names = FALSE, row.names = NULL)

  drap <- function(i) {
    f <- character()
    d <- tab$Difficulté[i]; r <- tab$`r item-reste`[i]; ar <- tab$`Alpha si retiré`[i]
    if (!is.na(d) && d > seuils$tct_facile) f <- c(f, "Trop facile")
    if (!is.na(d) && d < seuils$tct_difficile) f <- c(f, "Trop difficile")
    if (!is.na(r) && r < seuils$r_min) f <- c(f, "Discrimination faible")
    if (is.na(r)) f <- c(f, "Discrimination non calculable (variance nulle)")
    if (!is.na(ar) && !is.na(a_glob) && ar > a_glob + seuils$alpha_gain) f <- c(f, "Son retrait augmenterait l'alpha")
    paste(f, collapse = " ; ")
  }
  tab$Drapeaux <- vapply(seq_len(nrow(tab)), drap, "")

  comps <- unique(competences[ce])
  alpha_comp <- data.frame(
    Compétence = c("Ensemble de la grille", comps),
    `Nombre de CE` = c(length(ce), sapply(comps, function(cp) sum(competences[ce] == cp))),
    `Alpha de Cronbach` = c(a_glob, sapply(comps, function(cp) alpha_cronbach(mat[, competences[ce] == cp, drop = FALSE]))),
    check.names = FALSE, row.names = NULL)

  list(tableau = tab, alpha = alpha_comp, alpha_global = a_glob,
       n_drapeaux = sum(tab$Drapeaux != ""))
}

# ---- Corrélations ---------------------------------------------------------------

METHODES_COR <- c("Polychorique (recommandée pour des niveaux ordinaux)" = "polychorique",
                  "Spearman" = "spearman", "Pearson" = "pearson")

#' Matrice de corrélation entre critères (variance nulle -> NA).
matrice_cor <- function(m, methode = "polychorique") {
  ok <- apply(m, 2, function(x) length(unique(stats::na.omit(x))) > 1)
  r <- matrix(NA_real_, ncol(m), ncol(m), dimnames = list(colnames(m), colnames(m)))
  note <- NULL
  if (sum(ok) >= 2) {
    sous <- m[, ok, drop = FALSE]
    rr <- NULL
    if (methode == "polychorique") {
      rr <- tryCatch(suppressWarnings(suppressMessages(psych::polychoric(as.data.frame(sous))$rho)),
                     error = function(e) NULL)
      if (is.null(rr)) {
        note <- "Corrélations polychoriques non calculables : corrélations de Spearman affichées."
        methode <- "spearman"
      }
    }
    if (is.null(rr)) rr <- stats::cor(sous, use = "pairwise.complete.obs", method = methode)
    r[ok, ok] <- rr
  }
  diag(r) <- 1
  list(r = r, note = note)
}

#' Corrélations entre critères, compétence par compétence.
correlations_ce <- function(mat, competences, methode = "polychorique") {
  comps <- unique(competences[colnames(mat)])
  res <- lapply(comps, function(cp) {
    cols <- colnames(mat)[competences[colnames(mat)] == cp]
    if (length(cols) < 2) return(list(r = NULL, note = "Un seul critère : pas de corrélation à calculer."))
    matrice_cor(mat[, cols, drop = FALSE], methode)
  })
  setNames(res, comps)
}

#' Corrélations entre compétences (scores observés en % par compétence), avec IC
#' (transformation de Fisher) et corrélation corrigée pour l'atténuation.
correlations_comp <- function(mat, competences, K, methode = "pearson") {
  comps <- unique(competences[colnames(mat)])
  if (length(comps) < 2) return(NULL)
  sc <- sapply(comps, function(cp) {
    cols <- colnames(mat)[competences[colnames(mat)] == cp]
    100 * rowSums(mat[, cols, drop = FALSE], na.rm = TRUE) / (rowSums(!is.na(mat[, cols, drop = FALSE])) * (K - 1))
  })
  alpha <- sapply(comps, function(cp) alpha_cronbach(mat[, competences[colnames(mat)] == cp, drop = FALSE]))
  meth <- if (methode == "spearman") "spearman" else "pearson"
  out <- list()
  for (i in 1:(length(comps) - 1)) for (j in (i + 1):length(comps)) {
    ok <- stats::complete.cases(sc[, c(i, j)]); n <- sum(ok)
    r <- stats::cor(sc[ok, i], sc[ok, j], method = meth)
    z <- atanh(r); se <- 1 / sqrt(n - 3)
    corr <- if (!is.na(alpha[i]) && !is.na(alpha[j]) && alpha[i] > 0 && alpha[j] > 0) r / sqrt(alpha[i] * alpha[j]) else NA
    out[[length(out) + 1]] <- data.frame(`Compétence A` = comps[i], `Compétence B` = comps[j], n = n, r = unname(r),
                                         IC95 = sprintf("[%.2f ; %.2f]", tanh(z - 1.96 * se), tanh(z + 1.96 * se)),
                                         `r corrigé (atténuation)` = unname(corr), check.names = FALSE, row.names = NULL)
  }
  tab <- do.call(rbind, out)
  mat_r <- stats::cor(sc, use = "pairwise.complete.obs", method = meth)
  list(tableau = tab, matrice = mat_r, methode = meth)
}

#' Matrice de corrélation en HTML, cellules colorées selon la force de la relation.
html_matrice_cor <- function(r, digits = 2) {
  couleur <- function(v) {
    if (is.na(v)) return("#f1f1f1")
    a <- min(1, abs(v))
    if (v >= 0) sprintf("rgba(47,111,214,%.2f)", 0.08 + 0.6 * a) else sprintf("rgba(214,69,47,%.2f)", 0.08 + 0.6 * a)
  }
  htmltools::tags$table(class = "table table-sm table-bordered matrice-cor",
    htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th(""), lapply(colnames(r), htmltools::tags$th))),
    htmltools::tags$tbody(lapply(seq_len(nrow(r)), function(i) htmltools::tags$tr(
      htmltools::tags$th(rownames(r)[i]),
      lapply(seq_len(ncol(r)), function(j) {
        v <- r[i, j]
        if (j > i) return(htmltools::tags$td(""))   # triangle inférieur seulement
        htmltools::tags$td(style = paste0("background:", couleur(v), ";text-align:center;"),
                           if (is.na(v)) "—" else formatC(v, digits = digits, format = "f"))
      })))))
}
