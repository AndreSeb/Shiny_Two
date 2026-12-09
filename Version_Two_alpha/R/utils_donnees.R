# =============================================================================
# Étape 0 — Lecture, structure, recodage et cas problèmes
# =============================================================================

# ---- Lecture ----------------------------------------------------------------

#' Lit un fichier d'observations (xlsx, xls, ods, csv).
#' Retourne list(obs, grille, niveaux, descripteurs) ; les trois dernières
#' feuilles sont facultatives (NULL si absentes).
lire_fichier <- function(chemin, nom) {
  ext <- tolower(tools::file_ext(nom))
  feuilles <- list()

  if (ext %in% c("xlsx", "xls")) {
    noms <- readxl::excel_sheets(chemin)
    lire <- function(f) as.data.frame(readxl::read_excel(chemin, sheet = f, .name_repair = "minimal"))
  } else if (ext == "ods") {
    noms <- readODS::list_ods_sheets(chemin)
    lire <- function(f) as.data.frame(readODS::read_ods(chemin, sheet = f, .name_repair = "minimal"))
  } else if (ext %in% c("csv", "txt")) {
    return(list(obs = lire_csv(chemin), grille = NULL, niveaux = NULL, descripteurs = NULL))
  } else {
    stop("Format non pris en charge (.", ext, "). Formats acceptés : xlsx, xls, ods, csv.")
  }

  trouver <- function(motif) {
    i <- grep(motif, noms, ignore.case = TRUE)
    if (length(i)) noms[i[1]] else NULL
  }
  f_obs <- trouver("^observ") %||% noms[1]
  f_gr  <- trouver("^grille")
  f_niv <- trouver("^niveau")
  f_des <- trouver("^descript")

  list(
    obs          = lire(f_obs),
    grille       = if (!is.null(f_gr))  lire(f_gr)  else NULL,
    niveaux      = if (!is.null(f_niv)) lire(f_niv) else NULL,
    descripteurs = if (!is.null(f_des)) lire(f_des) else NULL
  )
}

#' Lecture CSV avec détection du séparateur et de l'encodage.
lire_csv <- function(chemin) {
  premiere <- readLines(chemin, n = 1, warn = FALSE, encoding = "UTF-8")
  sep <- if (lengths(regmatches(premiere, gregexpr(";", premiere))) >
             lengths(regmatches(premiere, gregexpr(",", premiere)))) ";" else ","
  enc <- if (all(validUTF8(readLines(chemin, warn = FALSE)))) "UTF-8" else "latin1"
  dec <- if (sep == ";") "," else "."
  as.data.frame(readr::read_delim(chemin, delim = sep, show_col_types = FALSE,
                                  locale = readr::locale(encoding = enc, decimal_mark = dec),
                                  name_repair = "minimal"))
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ---- Structure ----------------------------------------------------------------

#' Détecte la structure de l'échelle descriptive.
#' @param lettre_A_haut si codage alphabétique : TRUE = A est le niveau le plus élevé.
detecter_structure <- function(brut, lettre_A_haut = TRUE) {
  obs <- brut$obs
  noms <- names(obs)
  if (any(noms == "" | is.na(noms))) stop("Certaines colonnes de la feuille d'observations n'ont pas de nom.")
  if (anyDuplicated(noms)) stop("Colonnes en double : ", paste(unique(noms[duplicated(noms)]), collapse = ", "))

  col_id <- noms[grep("^(id|identifiant|matricule|etudiant|étudiant|code_?perm)", noms, ignore.case = TRUE)[1]]
  if (is.na(col_id)) col_id <- noms[1]
  col_gr <- noms[grep("^(groupe|group|classe|section)", noms, ignore.case = TRUE)[1]]
  if (is.na(col_gr)) col_gr <- NULL
  ce <- setdiff(noms, c(col_id, col_gr))
  if (length(ce) < 2) stop("Il faut au moins 2 colonnes de critères d'évaluation (CE).")

  # Rattachement CE -> compétence et intitulés
  competences <- setNames(rep("Compétence 1", length(ce)), ce)
  intitules   <- setNames(ce, ce)
  gr <- brut$grille
  if (!is.null(gr)) {
    names(gr) <- tolower(names(gr))
    c_ce   <- grep("^(ce|crit)", names(gr))[1]
    c_comp <- grep("^comp", names(gr))[1]
    c_int  <- grep("^(intitul|libell)", names(gr))[1]
    if (!is.na(c_ce)) {
      m <- match(ce, as.character(gr[[c_ce]]))
      if (!is.na(c_comp)) competences[!is.na(m)] <- as.character(gr[[c_comp]][m[!is.na(m)]])
      if (!is.na(c_int))  intitules[!is.na(m)]   <- as.character(gr[[c_int]][m[!is.na(m)]])
    }
  } else {
    pref <- sub("^([Cc]\\d+)[_.\\-].*$", "\\1", ce)
    if (all(pref != ce)) competences[] <- toupper(pref)
  }

  # Codage des niveaux
  valeurs <- unique(trimws(as.character(unlist(obs[ce]))))
  valeurs <- valeurs[!is.na(valeurs) & valeurs != ""]
  niv <- brut$niveaux
  if (!is.null(niv)) {
    names(niv) <- tolower(names(niv))
    c_code <- grep("^code", names(niv))[1]
    c_val  <- grep("^(valeur|rang|ordre)", names(niv))[1]
    c_int  <- grep("^(intitul|libell)", names(niv))[1]
    if (is.na(c_code) || is.na(c_val)) stop("La feuille « Niveaux » doit contenir les colonnes « Code » et « Valeur ».")
    v <- as.numeric(niv[[c_val]])
    niveaux <- data.frame(code = trimws(as.character(niv[[c_code]])),
                          valeur = v - min(v, na.rm = TRUE),
                          intitule = if (!is.na(c_int)) as.character(niv[[c_int]]) else as.character(niv[[c_code]]))
    codage <- if (all(suppressWarnings(!is.na(as.numeric(niveaux$code))))) "numérique" else
              if (all(grepl("^[A-Za-z]$", niveaux$code))) "alphabétique" else "libellé"
  } else if (all(suppressWarnings(!is.na(as.numeric(valeurs))))) {
    codage <- "numérique"
    v <- as.numeric(valeurs)
    if (any(v != round(v))) stop("Les niveaux numériques doivent être des entiers.")
    rng <- seq(min(v), max(v))
    niveaux <- data.frame(code = as.character(rng), valeur = rng - min(rng), intitule = paste("Niveau", rng))
  } else if (all(grepl("^[A-Za-z]$", valeurs))) {
    codage <- "alphabétique"
    lettres <- sort(unique(toupper(valeurs)))
    lettres <- LETTERS[seq(match(lettres[1], LETTERS), match(tail(lettres, 1), LETTERS))]
    ordre <- if (lettre_A_haut) rev(lettres) else lettres
    niveaux <- data.frame(code = ordre, valeur = seq_along(ordre) - 1, intitule = paste("Niveau", ordre))
  } else {
    stop("Les niveaux sont codés par des libellés (", paste(head(valeurs, 4), collapse = ", "),
         "…). Ajoutez une feuille « Niveaux » (colonnes Code, Valeur, Intitule) pour indiquer leur ordre.")
  }
  niveaux <- niveaux[order(niveaux$valeur), ]

  # Descripteurs (CE x niveau), facultatifs
  des <- brut$descripteurs
  descripteurs <- NULL
  if (!is.null(des)) {
    names(des) <- tolower(names(des))
    c_ce  <- grep("^(ce|crit)", names(des))[1]
    c_niv <- grep("^niv", names(des))[1]
    c_txt <- grep("^descript", names(des))[1]
    if (!any(is.na(c(c_ce, c_niv, c_txt))))
      descripteurs <- data.frame(ce = as.character(des[[c_ce]]),
                                 code = trimws(as.character(des[[c_niv]])),
                                 descripteur = as.character(des[[c_txt]]))
  }

  list(col_id = col_id, col_groupe = col_gr, ce = ce,
       competences = competences, intitules = intitules,
       codage = codage, niveaux = niveaux, K = nrow(niveaux),
       descripteurs = descripteurs)
}

# ---- Recodage -------------------------------------------------------------------

#' Recode les observations en entiers 0..K-1. Les codes inconnus deviennent NA
#' et sont listés dans `invalides`.
recoder <- function(obs, struct) {
  ce <- struct$ce
  table_codes <- setNames(struct$niveaux$valeur, toupper(struct$niveaux$code))
  mat <- matrix(NA_integer_, nrow(obs), length(ce), dimnames = list(NULL, ce))
  inval <- list()
  for (j in seq_along(ce)) {
    x <- trimws(as.character(obs[[ce[j]]]))
    x[x == ""] <- NA
    # « 2.0 » -> « 2 » pour les codes numériques lus comme réels
    if (struct$codage == "numérique") {
      xn <- suppressWarnings(as.numeric(x))
      x[!is.na(xn) & xn == round(xn)] <- as.character(xn[!is.na(xn) & xn == round(xn)])
    }
    v <- unname(table_codes[toupper(x)])
    bad <- which(!is.na(x) & is.na(v))
    if (length(bad)) inval[[length(inval) + 1]] <- data.frame(ligne = bad, ce = ce[j], valeur = x[bad])
    mat[, j] <- as.integer(v)
  }
  ids <- as.character(obs[[struct$col_id]])
  groupes <- if (!is.null(struct$col_groupe)) as.character(obs[[struct$col_groupe]]) else NULL
  list(mat = mat, ids = ids, groupes = groupes,
       invalides = if (length(inval)) do.call(rbind, inval) else
         data.frame(ligne = integer(), ce = character(), valeur = character()))
}

# ---- Rapport de structure -------------------------------------------------------

rapport_structure <- function(struct, rec) {
  data.frame(
    Élément = c("Nombre d'étudiants", "Nombre de compétences", "Nombre de critères (CE)",
                "Nombre de niveaux", "Type de codage des niveaux", "Nombre de groupes",
                "Colonne identifiant", "Colonne groupe"),
    Valeur = c(nrow(rec$mat), length(unique(struct$competences)), length(struct$ce),
               struct$K, struct$codage,
               if (is.null(rec$groupes)) "0 (aucune colonne groupe)" else length(unique(na.omit(rec$groupes))),
               struct$col_id, struct$col_groupe %||% "—"),
    check.names = FALSE)
}

tableau_grille <- function(struct) {
  data.frame(CE = struct$ce, Intitulé = unname(struct$intitules[struct$ce]),
             Compétence = unname(struct$competences[struct$ce]), check.names = FALSE)
}

#' Distribution des niveaux par CE (effectifs) + taux de manquants.
distribution_niveaux <- function(mat, struct) {
  K <- struct$K
  d <- t(apply(mat, 2, function(x) tabulate(x + 1L, nbins = K)))
  colnames(d) <- paste0(struct$niveaux$code, " (", struct$niveaux$valeur, ")")
  data.frame(CE = colnames(mat), d, `Manquants (%)` = round(100 * colMeans(is.na(mat)), 1),
             check.names = FALSE)
}

# ---- Cas problèmes --------------------------------------------------------------

#' Identifie tous les cas problèmes sur les données ACTIVES (après exclusions).
#' Retourne un data.frame avec une clé unique par cas.
cas_problemes <- function(mat, ids, groupes, struct, invalides, seuils,
                          lignes_actives, ce_actifs) {
  K <- struct$K
  out <- list()
  ajouter <- function(cible, cle_obj, etiquette, probleme, valeur)
    out[[length(out) + 1]] <<- data.frame(cible = cible, objet = cle_obj, etiquette = etiquette,
                                          probleme = probleme, valeur = valeur)
  m <- mat[lignes_actives, ce_actifs, drop = FALSE]
  id_a <- ids[lignes_actives]

  # --- Étudiants
  n_obs <- rowSums(!is.na(m))
  tx_na <- rowMeans(is.na(m))
  mn <- suppressWarnings(apply(m, 1, min, na.rm = TRUE))
  mx <- suppressWarnings(apply(m, 1, max, na.rm = TRUE))
  for (k in seq_along(lignes_actives)) {
    L <- lignes_actives[k]; et <- sprintf("%s (ligne %d)", id_a[k], L)
    if (n_obs[k] == 0) { ajouter("Étudiant", L, et, "Toutes les réponses manquantes", "100 % manquant"); next }
    if (mx[k] == 0) ajouter("Étudiant", L, et, "Score de 0 % (niveau minimal à tous les CE)", "0 %")
    if (mn[k] == K - 1) ajouter("Étudiant", L, et, "Score de 100 % (niveau maximal à tous les CE)", "100 %")
    if (tx_na[k] > seuils$manquants_etud)
      ajouter("Étudiant", L, et, "Taux de manquants élevé", sprintf("%.0f %%", 100 * tx_na[k]))
  }
  vide <- which(is.na(id_a) | trimws(id_a) == "")
  for (k in vide) ajouter("Étudiant", lignes_actives[k], sprintf("(vide) (ligne %d)", lignes_actives[k]),
                          "Identifiant absent", "—")
  dup <- which(duplicated(id_a) | duplicated(id_a, fromLast = TRUE))
  dup <- setdiff(dup, vide)
  for (k in dup) ajouter("Étudiant", lignes_actives[k], sprintf("%s (ligne %d)", id_a[k], lignes_actives[k]),
                         "Identifiant en double", id_a[k])

  # --- Critères
  for (j in seq_along(ce_actifs)) {
    x <- m[, j]; c <- ce_actifs[j]; xo <- x[!is.na(x)]
    if (length(xo) > 0 && length(unique(xo)) == 1) {
      lib <- if (xo[1] == 0) "Tous les étudiants au niveau minimal (0 %)" else
             if (xo[1] == K - 1) "Tous les étudiants au niveau maximal (100 %)" else
             "Tous les étudiants au même niveau intermédiaire"
      ajouter("Critère", c, c, paste(lib, "— variance nulle"), paste("niveau", struct$niveaux$code[xo[1] + 1]))
    }
    eff <- tabulate(xo + 1L, nbins = K)
    jamais <- which(eff == 0)
    rares  <- which(eff > 0 & eff < seuils$niveau_rare)
    if (length(jamais) && length(unique(xo)) > 1)
      ajouter("Critère", c, c, "Niveau(x) jamais utilisé(s)",
              paste(struct$niveaux$code[jamais], collapse = ", "))
    if (length(rares))
      ajouter("Critère", c, c, sprintf("Niveau(x) très peu utilisé(s) (< %d)", seuils$niveau_rare),
              paste0(struct$niveaux$code[rares], " (n=", eff[rares], ")", collapse = ", "))
    tx <- mean(is.na(x))
    if (tx > seuils$manquants_ce) ajouter("Critère", c, c, "Taux de manquants élevé", sprintf("%.0f %%", 100 * tx))
  }

  # --- Codes hors échelle
  if (nrow(invalides)) {
    iv <- invalides[invalides$ligne %in% lignes_actives & invalides$ce %in% ce_actifs, ]
    for (i in seq_len(nrow(iv)))
      ajouter("Étudiant et critère", iv$ligne[i],
              sprintf("%s (ligne %d) × %s", ids[iv$ligne[i]], iv$ligne[i], iv$ce[i]),
              "Valeur hors de l'échelle (code inconnu) — traitée comme manquante", iv$valeur[i])
  }

  res <- if (length(out)) do.call(rbind, out) else
    data.frame(cible = character(), objet = character(), etiquette = character(),
               probleme = character(), valeur = character())
  res$objet <- as.character(res$objet)
  res
}

# ---- Données actives -----------------------------------------------------------

#' Matrice prête pour l'analyse (exclusions et stratégie des manquants appliquées).
donnees_actives <- function(rec, lignes_actives, ce_actifs, strategie_na = "conserver") {
  m <- rec$mat[lignes_actives, ce_actifs, drop = FALSE]
  if (strategie_na == "imputer_mediane") {
    for (j in seq_len(ncol(m))) {
      med <- stats::median(m[, j], na.rm = TRUE)
      m[is.na(m[, j]), j] <- as.integer(round(med))
    }
  }
  list(mat = m, ids = rec$ids[lignes_actives],
       groupes = if (!is.null(rec$groupes)) rec$groupes[lignes_actives] else NULL,
       lignes = lignes_actives)
}
