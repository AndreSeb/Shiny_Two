# =============================================================================
# Étape 4 — Scores des étudiants
# =============================================================================

FORMATS_SCORES <- c(
  "Score brut"                       = "brut",
  "Pourcentage"                      = "pct",
  "Score par compétence (brut et %)" = "comp",
  "Score TRI par compétence (θ, EAP) et erreur-type" = "theta",
  "Score TRI remis sur 100"          = "theta100")

#' θ -> 0..100 (transformation linéaire de [-3 ; 3], bornée).
theta_sur_100 <- function(th) pmin(100, pmax(0, (th + 3) / 6 * 100))

calculer_scores <- function(da, struct, theta, formats) {
  m <- da$mat; K1 <- struct$K - 1
  out <- data.frame(Identifiant = da$ids, check.names = FALSE)
  if (!is.null(da$groupes)) out$Groupe <- da$groupes
  max_obs <- rowSums(!is.na(m)) * K1
  if ("brut" %in% formats) {
    out$`Score brut` <- rowSums(m, na.rm = TRUE)
    out$`Score max. possible` <- max_obs
  }
  if ("pct" %in% formats) out$`Pourcentage` <- round(100 * rowSums(m, na.rm = TRUE) / max_obs, 1)
  comps <- unique(struct$competences[colnames(m)])
  if ("comp" %in% formats) for (cp in comps) {
    cols <- colnames(m)[struct$competences[colnames(m)] == cp]
    s <- rowSums(m[, cols, drop = FALSE], na.rm = TRUE)
    mx <- rowSums(!is.na(m[, cols, drop = FALSE])) * K1
    out[[paste0(cp, " — brut")]] <- s
    out[[paste0(cp, " — %")]] <- round(100 * s / mx, 1)
  }
  if (!is.null(theta)) {
    if ("theta" %in% formats) for (k in colnames(theta$theta)) {
      out[[paste0(k, " — θ")]] <- round(theta$theta[, k], 3)
      out[[paste0(k, " — SE(θ)")]] <- round(theta$se[, k], 3)
    }
    if ("theta100" %in% formats) for (k in colnames(theta$theta))
      out[[paste0(k, " — θ sur 100")]] <- round(theta_sur_100(theta$theta[, k]), 1)
  }
  out
}

#' Données longues pour la heatmap étudiants × CE.
donnees_heatmap <- function(da, struct, groupe = NULL) {
  m <- da$mat; ids <- make.unique(da$ids)
  keep <- if (!is.null(groupe) && groupe != "Tous" && !is.null(da$groupes)) da$groupes == groupe else rep(TRUE, nrow(m))
  m <- m[keep, , drop = FALSE]; ids <- ids[keep]
  ordre <- ids[order(rowSums(m, na.rm = TRUE))]
  data.frame(Étudiant = factor(rep(ids, ncol(m)), levels = ordre),
             CE = factor(rep(colnames(m), each = nrow(m)), levels = colnames(m)),
             Niveau = factor(struct$niveaux$code[as.vector(m) + 1], levels = struct$niveaux$code),
             check.names = FALSE)
}
