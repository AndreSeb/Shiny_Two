# =============================================================================
# Étapes 2 et 3 — Théorie de la réponse aux items (GRM, une dimension par
# compétence) et fonctionnement différentiel des items (FDI)
# =============================================================================

#' Vérifications bloquantes avant la TRI (rien n'est retiré automatiquement :
#' on indique à l'utilisateur quoi corriger à l'étape 0).
prealables_tri <- function(mat) {
  pb <- character()
  vide <- which(rowSums(!is.na(mat)) == 0)
  if (length(vide)) pb <- c(pb, sprintf("%d étudiant(s) sans aucune réponse (lignes actives %s).",
                                        length(vide), paste(head(vide, 10), collapse = ", ")))
  var0 <- colnames(mat)[apply(mat, 2, function(x) length(unique(stats::na.omit(x))) < 2)]
  if (length(var0)) pb <- c(pb, paste0("Critère(s) à variance nulle : ", paste(var0, collapse = ", "), "."))
  pb
}

#' Syntaxe mirt.model : une dimension par compétence, dimensions corrélées.
syntaxe_modele <- function(ce, competences, structure = c("multi", "uni")) {
  structure <- match.arg(structure)
  comps <- unique(competences[ce])
  if (structure == "uni" || length(comps) == 1)
    return(list(syntaxe = sprintf("F1 = 1-%d", length(ce)), facteurs = c(F1 = "Global"), D = 1))
  lignes <- vapply(seq_along(comps), function(k)
    sprintf("F%d = %s", k, paste(which(competences[ce] == comps[k]), collapse = ",")), "")
  fac <- setNames(comps, paste0("F", seq_along(comps)))
  list(syntaxe = paste(c(lignes, paste0("COV = ", paste(names(fac), collapse = "*"))), collapse = "\n"),
       facteurs = fac, D = length(comps))
}

#' Ajuste le GRM.
ajuster_grm <- function(mat, competences, structure = "multi") {
  ce <- colnames(mat)
  sm <- syntaxe_modele(ce, competences, structure)
  methode <- if (sm$D <= 3) "EM" else "QMCEM"
  df <- as.data.frame(mat)
  mod <- mirt::mirt(df, mirt::mirt.model(sm$syntaxe), itemtype = "graded", SE = TRUE,
                    method = methode, verbose = FALSE, technical = list(NCYCLES = 2000))
  list(mod = mod, facteurs = sm$facteurs, D = sm$D, methode = methode, syntaxe = sm$syntaxe,
       converge = isTRUE(mirt::extract.mirt(mod, "converged")),
       categories = lapply(df, function(x) sort(unique(stats::na.omit(x)))))
}

#' Paramètres a (SE, IC) et b (SE approx. par la méthode delta) par CE.
parametres_items <- function(ajust, competences) {
  co <- mirt::coef(ajust$mod, printSE = TRUE)
  ce <- names(ajust$categories)
  fac_de <- function(c) names(ajust$facteurs)[match(competences[c], ajust$facteurs)] %||% "F1"
  lignes <- lapply(seq_along(ce), function(i) {
    m <- co[[ce[i]]]
    acols <- grep("^a\\d+$", colnames(m)); dcols <- grep("^d\\d+$", colnames(m))
    aj <- acols[which.max(abs(m["par", acols]))]
    a <- m["par", aj]; se_a <- m["SE", aj]
    d <- m["par", dcols]; se_d <- m["SE", dcols]
    b <- -d / a
    se_b <- sqrt((se_d / a)^2 + (d * se_a / a^2)^2)
    data.frame(CE = ce[i], Compétence = if (ajust$D == 1) "Global" else unname(competences[ce[i]]),
               a = a, SE_a = se_a, IC_a_inf = a - 1.96 * se_a, IC_a_sup = a + 1.96 * se_a,
               b = I(list(unname(b))), SE_b = I(list(unname(se_b))), d = I(list(unname(d))),
               check.names = FALSE)
  })
  do.call(rbind, lignes)
}

#' Mise en forme lisible des paramètres (une colonne par seuil).
tableau_parametres <- function(par) {
  kmax <- max(lengths(par$b))
  b <- t(sapply(par$b, function(x) c(x, rep(NA, kmax - length(x)))))
  seb <- t(sapply(par$SE_b, function(x) c(x, rep(NA, kmax - length(x)))))
  if (kmax == 1) { b <- t(b); seb <- t(seb) }
  out <- data.frame(CE = par$CE, Compétence = par$Compétence, a = par$a, `SE(a)` = par$SE_a,
                    `IC95 a` = sprintf("[%.2f ; %.2f]", par$IC_a_inf, par$IC_a_sup), check.names = FALSE)
  for (k in seq_len(kmax)) {
    out[[paste0("b", k)]] <- b[, k]
    out[[paste0("SE(b", k, ")")]] <- seb[, k]
  }
  out
}

#' Corrélations entre compétences avec SE et IC.
correlations_competences <- function(ajust) {
  if (ajust$D < 2) return(NULL)
  gp <- mirt::coef(ajust$mod, printSE = TRUE)$GroupPars
  out <- list()
  for (i in 2:ajust$D) for (j in 1:(i - 1)) {
    nm <- sprintf("COV_%d%d", i, j)
    if (!nm %in% colnames(gp)) next
    r <- gp["par", nm]; se <- gp["SE", nm]
    out[[length(out) + 1]] <- data.frame(`Compétence A` = unname(ajust$facteurs[j]), `Compétence B` = unname(ajust$facteurs[i]),
                                         r = r, SE = se, `IC95` = sprintf("[%.2f ; %.2f]", r - 1.96 * se, min(1, r + 1.96 * se)),
                                         check.names = FALSE)
  }
  do.call(rbind, out)
}

#' Ajustement des items : S-X2 (référence pour le GRM) et Infit/Outfit (complément).
ajustement_items <- function(ajust, mat, competences) {
  sx2 <- tryCatch({
    f <- mirt::itemfit(ajust$mod, fit_stats = "S_X2", na.rm = TRUE, p.adjust = "BH")
    data.frame(CE = f$item, S_X2 = f$S_X2, ddl = f$df.S_X2, p_ajuste = f$p.S_X2)
  }, error = function(e) NULL)
  note <- NULL
  inf <- tryCatch({
    f <- mirt::itemfit(ajust$mod, fit_stats = "infit", na.rm = TRUE)
    data.frame(CE = f$item, Infit = f$infit, Outfit = f$outfit)
  }, error = function(e) NULL)
  if (is.null(inf) && ajust$D > 1) {
    # Repli : GRM unidimensionnel par compétence (équivalent pour une structure simple)
    note <- "Infit/Outfit calculés sur un GRM unidimensionnel par compétence (non calculables directement dans le modèle multidimensionnel)."
    inf <- do.call(rbind, lapply(unique(competences[colnames(mat)]), function(cp) {
      cols <- colnames(mat)[competences[colnames(mat)] == cp]
      if (length(cols) < 2) return(NULL)
      tryCatch({
        mu <- mirt::mirt(as.data.frame(mat[, cols, drop = FALSE]), 1, itemtype = "graded", verbose = FALSE)
        f <- mirt::itemfit(mu, fit_stats = "infit", na.rm = TRUE)
        data.frame(CE = f$item, Infit = f$infit, Outfit = f$outfit)
      }, error = function(e) NULL)
    }))
  }
  if (is.null(sx2) && is.null(inf)) return(list(tableau = NULL, note = "Indices d'ajustement non calculables."))
  tab <- data.frame(CE = colnames(mat))
  if (!is.null(sx2)) tab <- merge(tab, sx2, by = "CE", all.x = TRUE, sort = FALSE)
  if (!is.null(inf)) tab <- merge(tab, inf, by = "CE", all.x = TRUE, sort = FALSE)
  tab <- tab[match(colnames(mat), tab$CE), ]
  list(tableau = tab, note = note)
}

#' Ajustement global (M2, RMSEA, CFI, TLI) si calculable.
ajustement_global <- function(ajust, calculer_m2 = FALSE) {
  m2 <- if (calculer_m2) tryCatch(mirt::M2(ajust$mod, type = "C2", na.rm = TRUE), error = function(e) NULL) else NULL
  base <- data.frame(Indice = c("Log-vraisemblance", "AIC", "BIC"),
                     Valeur = c(mirt::extract.mirt(ajust$mod, "logLik"),
                                mirt::extract.mirt(ajust$mod, "AIC"),
                                mirt::extract.mirt(ajust$mod, "BIC")))
  if (is.null(m2)) return(base)
  rbind(base, data.frame(Indice = c("M2", "ddl", "p", "RMSEA", "CFI", "TLI"),
                         Valeur = c(m2$M2, m2$df, m2$p, m2$RMSEA, m2$CFI, m2$TLI)))
}

#' Scores θ (EAP) avec SE et fidélité marginale empirique par compétence.
scores_theta <- function(ajust) {
  fs <- mirt::fscores(ajust$mod, method = "EAP", full.scores.SE = TRUE, verbose = FALSE)
  D <- ajust$D
  th <- fs[, seq_len(D), drop = FALSE]; se <- fs[, D + seq_len(D), drop = FALSE]
  colnames(th) <- colnames(se) <- unname(ajust$facteurs)
  fid <- sapply(seq_len(D), function(k) {
    v <- stats::var(th[, k]); v / (v + mean(se[, k]^2))
  })
  list(theta = th, se = se,
       fiabilite = data.frame(Compétence = unname(ajust$facteurs), `Fidélité marginale` = fid, check.names = FALSE))
}

# ---- Courbes GRM (calcul direct à partir de a et d) -----------------------------

prob_grm <- function(theta, a, d) {
  # P*(X >= k) = logistic(a*theta + d_k), k = 1..m
  ps <- sapply(d, function(dk) stats::plogis(a * theta + dk))
  if (is.null(dim(ps))) ps <- matrix(ps, nrow = length(theta))
  ps <- cbind(1, ps, 0)
  p <- ps[, -ncol(ps), drop = FALSE] - ps[, -1, drop = FALSE]
  pmax(p, 1e-12)
}

info_grm <- function(theta, a, d) {
  ps <- sapply(d, function(dk) stats::plogis(a * theta + dk))
  if (is.null(dim(ps))) ps <- matrix(ps, nrow = length(theta))
  ps <- cbind(1, ps, 0)
  w <- ps * (1 - ps)
  num <- (w[, -ncol(w), drop = FALSE] - w[, -1, drop = FALSE])^2
  p <- pmax(ps[, -ncol(ps), drop = FALSE] - ps[, -1, drop = FALSE], 1e-12)
  a^2 * rowSums(num / p)
}

courbes_item <- function(par_ligne, categories, niveaux, theta = seq(-4, 4, length.out = 161)) {
  a <- par_ligne$a; d <- par_ligne$d[[1]]
  p <- prob_grm(theta, a, d)
  codes <- niveaux$code[match(categories, niveaux$valeur)]
  list(prob = data.frame(theta = rep(theta, ncol(p)), p = as.vector(p),
                         niveau = factor(rep(codes, each = length(theta)), levels = codes)),
       info = data.frame(theta = theta, info = info_grm(theta, a, d)))
}

#' Information et fidélité conditionnelle par compétence (somme des CE).
information_competences <- function(par, theta = seq(-4, 4, length.out = 161)) {
  do.call(rbind, lapply(unique(par$Compétence), function(cp) {
    idx <- which(par$Compétence == cp)
    inf <- Reduce(`+`, lapply(idx, function(i) info_grm(theta, par$a[i], par$d[[i]])))
    data.frame(theta = theta, info = inf, Compétence = cp)
  }))
}

# ---- Signalements TRI par item ---------------------------------------------------

drapeaux_items_tri <- function(par, fit, categories, mat, niveaux, seuils) {
  theta <- seq(-4, 4, length.out = 161)
  out <- lapply(seq_len(nrow(par)), function(i) {
    f <- character()
    a <- par$a[i]; b <- par$b[[i]]
    if (a < seuils$a_min) f <- c(f, sprintf("Discrimination faible (a = %.2f)", a))
    if (length(b) > 1) {
      ec <- diff(sort(b))
      if (any(ec < seuils$ecart_b_min)) f <- c(f, sprintf("Seuils trop rapprochés (écart min. = %.2f)", min(ec)))
    }
    p <- prob_grm(theta, a, par$d[[i]])
    dom <- unique(apply(p, 1, which.max))
    jamais <- setdiff(seq_len(ncol(p)), dom)
    if (length(jamais)) {
      codes <- niveaux$code[match(categories[[i]][jamais], niveaux$valeur)]
      f <- c(f, paste0("Niveau(x) jamais le plus probable : ", paste(codes, collapse = ", ")))
    }
    if (all(b < -seuils$b_extreme)) f <- c(f, "Tous les seuils très bas (CE trop facile)")
    if (all(b > seuils$b_extreme)) f <- c(f, "Tous les seuils très élevés (CE trop difficile)")
    if (!is.null(fit)) {
      r <- fit[fit$CE == par$CE[i], ]
      if (nrow(r) && "p_ajuste" %in% names(r) && !is.na(r$p_ajuste) && r$p_ajuste < seuils$p_sx2)
        f <- c(f, sprintf("Mauvais ajustement S-X² (p ajusté = %.3f)", r$p_ajuste))
      for (s in intersect(c("Infit", "Outfit"), names(r)))
        if (nrow(r) && !is.na(r[[s]]) && (r[[s]] < seuils$infit_min || r[[s]] > seuils$infit_max))
          f <- c(f, sprintf("%s hors intervalle (%.2f)", s, r[[s]]))
    }
    eff <- tabulate(mat[, par$CE[i]] + 1L, nbins = nrow(niveaux))
    rares <- which(eff > 0 & eff < seuils$niveau_rare)
    if (length(rares)) f <- c(f, paste0("Niveau(x) peu utilisé(s) : ", paste(niveaux$code[rares], collapse = ", ")))
    paste(f, collapse = " ; ")
  })
  data.frame(CE = par$CE, Compétence = par$Compétence, Drapeaux = unlist(out))
}

#' Garde-fous du modèle (compétence < n CE, corrélations élevées, fidélité, convergence, effectif).
drapeaux_modele <- function(ajust, competences, cors, fiab, n, seuils) {
  f <- character()
  if (!ajust$converge) f <- c(f, "Le modèle n'a pas convergé : interpréter les résultats avec prudence.")
  if (ajust$D > 1) {
    nb <- table(competences[names(ajust$categories)])
    petites <- names(nb)[nb < seuils$n_ce_min_comp]
    if (length(petites)) f <- c(f, sprintf("Compétence(s) mesurée(s) par moins de %d CE : %s (dimension mal identifiée).",
                                           seuils$n_ce_min_comp, paste(petites, collapse = ", ")))
  }
  if (!is.null(cors)) {
    hautes <- cors[cors$r > seuils$cor_max, ]
    for (i in seq_len(nrow(hautes)))
      f <- c(f, sprintf("Corrélation très élevée entre « %s » et « %s » (r = %.2f) : ces compétences ne se distinguent pas empiriquement.",
                        hautes$`Compétence A`[i], hautes$`Compétence B`[i], hautes$r[i]))
  }
  basses <- fiab[fiab$`Fidélité marginale` < seuils$fiabilite_min, ]
  for (i in seq_len(nrow(basses)))
    f <- c(f, sprintf("Fidélité marginale faible pour « %s » (%.2f).", basses$Compétence[i], basses$`Fidélité marginale`[i]))
  npar <- mirt::extract.mirt(ajust$mod, "nest")
  if (n < 5 * npar) f <- c(f, sprintf("Effectif faible (%d étudiants) par rapport au nombre de paramètres estimés (%d).", n, npar))
  f
}

#' Comparaison facultative unidimensionnel vs une dimension par compétence.
comparer_uni_multi <- function(mat, competences, ajust_multi) {
  uni <- ajuster_grm(mat, competences, "uni")
  a <- mirt::anova(uni$mod, ajust_multi$mod)
  data.frame(Modèle = c("Unidimensionnel", "Une dimension par compétence"),
             AIC = a$AIC, BIC = a$BIC, logLik = a$logLik,
             X2 = c(NA, a$X2[2]), ddl = c(NA, a$df[2]), p = c(NA, a$p[2]), check.names = FALSE)
}

# ---- Fonctionnement différentiel des items (FDI) ---------------------------------

#' FDI par groupe : GRM multigroupe unidimensionnel par compétence (équivalent à la
#' structure simple), test du rapport de vraisemblance item par item (schéma
#' « drop » : on libère les paramètres de l'item testé, les autres servent d'ancres).
analyse_fdi <- function(mat, groupes, competences, niveaux, seuils, progression = NULL) {
  g <- factor(groupes)
  tailles <- table(g)
  alertes <- character()
  petits <- names(tailles)[tailles < seuils$n_groupe_min]
  if (length(petits)) alertes <- c(alertes, sprintf("Groupe(s) à faible effectif (< %d) : %s. L'analyse est peu fiable.",
                                                   seuils$n_groupe_min, paste0(petits, " (n=", tailles[petits], ")", collapse = ", ")))
  theta <- seq(-4, 4, length.out = 81); w <- stats::dnorm(theta); w <- w / sum(w)
  K1 <- nrow(niveaux) - 1
  res <- list(); comps <- unique(competences[colnames(mat)])
  for (cp in comps) {
    cols <- colnames(mat)[competences[colnames(mat)] == cp]
    if (length(cols) < 2) {
      alertes <- c(alertes, sprintf("« %s » : moins de 2 CE, FDI non testable.", cp)); next
    }
    sous <- as.data.frame(mat[, cols, drop = FALSE])
    # Niveaux absents dans un groupe
    for (c in cols) {
      cats <- sort(unique(stats::na.omit(sous[[c]])))
      for (gr in levels(g)) {
        manq <- setdiff(cats, unique(stats::na.omit(sous[[c]][g == gr])))
        if (length(manq)) alertes <- c(alertes, sprintf("%s : niveau(x) %s jamais utilisé(s) dans le groupe %s.",
                                                       c, paste(niveaux$code[match(manq, niveaux$valeur)], collapse = ", "), gr))
      }
    }
    mg <- tryCatch(mirt::multipleGroup(sous, 1, group = g, itemtype = "graded",
                                       invariance = c("slopes", "intercepts", "free_means", "free_var", cols),
                                       verbose = FALSE),
                   error = function(e) { alertes <<- c(alertes, sprintf("« %s » : modèle multigroupe non estimable (%s).", cp, conditionMessage(e))); NULL })
    if (is.null(mg)) next
    if (!isTRUE(mirt::extract.mirt(mg, "converged")))
      alertes <- c(alertes, sprintf("« %s » : le modèle multigroupe n'a pas convergé.", cp))
    for (c in cols) {
      if (!is.null(progression)) progression(c)
      pn <- colnames(mirt::coef(mg, simplify = TRUE)[[1]]$items)
      it <- mirt::coef(mg, simplify = TRUE)[[1]]$items[c, ]
      wp <- intersect(c("a1", paste0("d", 1:20)), pn[!is.na(it)])
      # Modèle où les paramètres de l'item testé sont libres entre groupes
      modele_libre <- tryCatch(suppressWarnings(mirt::DIF(mg, which.par = wp, items2test = c, scheme = "drop",
                                                          return_models = TRUE, verbose = FALSE))[[c]],
                               error = function(e) NULL)
      if (is.null(modele_libre)) { alertes <- c(alertes, sprintf("%s : test de FDI non calculable.", c)); next }
      # Test du rapport de vraisemblance : modèle contraint vs item libre
      av <- tryCatch(suppressWarnings(mirt::anova(mg, modele_libre, verbose = FALSE)), error = function(e) NULL)
      x2 <- p <- ddl <- NA
      if (!is.null(av) && nrow(av) == 2) { x2 <- av$X2[2]; ddl <- av$df[2]; p <- av$p[2] }
      # Taille d'effet : écart moyen (pondéré par N(0,1)) entre scores attendus des groupes,
      # en proportion de l'échelle ; max sur les paires de groupes.
      effet <- NA; courbes <- NULL
      if (!is.null(modele_libre)) {
        ex <- sapply(levels(g), function(gr) {
          it <- mirt::extract.item(mirt::extract.group(modele_libre, gr), c)
          mirt::expected.item(it, matrix(theta))
        })
        paires <- utils::combn(ncol(ex), 2)
        effet <- max(apply(paires, 2, function(pp) sum(w * abs(ex[, pp[1]] - ex[, pp[2]])))) / K1
        courbes <- data.frame(theta = rep(theta, ncol(ex)), score = as.vector(ex),
                              groupe = rep(levels(g), each = length(theta)))
      }
      res[[c]] <- list(ligne = data.frame(CE = c, Compétence = cp, X2 = x2, ddl = ddl, p = p, Effet = effet),
                       courbes = courbes)
    }
  }
  if (!length(res)) return(list(tableau = NULL, courbes = list(), alertes = alertes, tailles = tailles))
  tab <- do.call(rbind, lapply(res, `[[`, "ligne"))
  tab$p_ajuste <- stats::p.adjust(tab$p, "BH")
  tab$FDI <- ifelse(!is.na(tab$p_ajuste) & tab$p_ajuste < 0.05,
                    ifelse(!is.na(tab$Effet) & tab$Effet >= seuils$dif_effet_min, "FDI important", "FDI significatif mais faible"),
                    "Pas de FDI détecté")
  # Comparaisons par paires (plus de deux groupes) pour les CE signalés
  paires <- NULL
  if (nlevels(g) > 2) {
    sig <- tab$CE[tab$FDI != "Pas de FDI détecté"]
    paires <- do.call(rbind, lapply(sig, function(c) {
      cp <- competences[c]; cols <- colnames(mat)[competences[colnames(mat)] == cp]
      do.call(rbind, apply(utils::combn(levels(g), 2), 2, function(pp) {
        keep <- g %in% pp
        out <- tryCatch({
          mg2 <- mirt::multipleGroup(as.data.frame(mat[keep, cols, drop = FALSE]), 1, group = droplevels(g[keep]),
                                     itemtype = "graded", verbose = FALSE,
                                     invariance = c("slopes", "intercepts", "free_means", "free_var", cols))
          it <- mirt::coef(mg2, simplify = TRUE)[[1]]$items[c, ]
          wp <- intersect(c("a1", paste0("d", 1:20)), names(it)[!is.na(it)])
          r <- mirt::DIF(mg2, which.par = wp, items2test = c, scheme = "drop", verbose = FALSE, p.adjust = "none")
          r$p[1]
        }, error = function(e) NA)
        data.frame(CE = c, Paire = paste(pp, collapse = " vs "), p = out)
      }))
    }))
    if (!is.null(paires) && nrow(paires)) paires$p_ajuste <- stats::p.adjust(paires$p, "BH")
  }
  list(tableau = tab, courbes = lapply(res, `[[`, "courbes"), alertes = unique(alertes),
       tailles = tailles, paires = paires)
}
