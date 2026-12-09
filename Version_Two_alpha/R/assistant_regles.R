# =============================================================================
# Assistant d'interprétation — Niveau 1 : système expert à règles
# Chaque constat indique la règle déclenchée et les valeurs observées.
# La base de règles est documentée dans docs/regles_assistant.md.
# =============================================================================

constat <- function(etape, cible, texte, piste, regle, valeurs)
  data.frame(Étape = etape, Cible = cible, Constat = texte, Piste = piste,
             Règle = regle, Valeurs = valeurs, check.names = FALSE)

#' @param res liste des résultats disponibles (cas, tct, tri, fdi) ; les éléments
#'   absents sont ignorés.
assistant_regles <- function(res, struct, seuils) {
  out <- list()
  add <- function(x) out[[length(out) + 1]] <<- x

  # --- Étape 0
  cas <- res$cas
  if (!is.null(cas) && nrow(cas)) {
    n_ext <- sum(grepl("Score de (0|100) %", cas$probleme))
    if (n_ext)
      add(constat("0", "Étudiants", sprintf("%d étudiant(s) ont un score de 0 %% ou de 100 %%.", n_ext),
                  "Leur position sur l'échelle ne peut pas être estimée précisément. Décidez s'il faut les conserver (θ estimé par EAP, peu informatif) ou les exclure de l'analyse.",
                  "R0.1 — Scores extrêmes", paste(n_ext, "cas")))
    v0 <- cas[grepl("variance nulle", cas$probleme), ]
    for (i in seq_len(nrow(v0)))
      add(constat("0", v0$objet[i], sprintf("%s ne distingue aucun étudiant (%s).", v0$objet[i], tolower(sub(" —.*", "", v0$probleme[i]))),
                  "Ce critère ne peut pas être analysé (TCT et TRI). Vérifiez la saisie ; s'il est correct, envisagez de l'exclure de l'analyse et de revoir son exigence pour la prochaine passation.",
                  "R0.2 — Variance nulle", v0$valeur[i]))
    nj <- cas[grepl("jamais utilisé", cas$probleme), ]
    for (i in seq_len(nrow(nj)))
      add(constat("0", nj$objet[i], sprintf("%s : le ou les niveaux %s ne sont jamais utilisés.", nj$objet[i], nj$valeur[i]),
                  "Envisagez de fusionner ce niveau avec un niveau adjacent ou de reformuler son descripteur pour la prochaine passation.",
                  "R0.3 — Niveau jamais utilisé", nj$valeur[i]))
    inv <- cas[grepl("hors de l'échelle", cas$probleme), ]
    if (nrow(inv))
      add(constat("0", "Données", sprintf("%d valeur(s) hors de l'échelle ont été traitées comme manquantes.", nrow(inv)),
                  "Corrigez ces valeurs dans le fichier source et déposez-le de nouveau (boucle de correction des données).",
                  "R0.4 — Code inconnu", paste(unique(inv$valeur), collapse = ", ")))
  }

  # --- Étape 1 (TCT)
  t <- res$tct$tableau
  if (!is.null(t)) for (i in seq_len(nrow(t))) {
    d <- t$Difficulté[i]; r <- t$`r item-reste`[i]; c <- t$CE[i]
    if (!is.na(d) && !is.na(r) && d > seuils$tct_facile && r < seuils$r_min)
      add(constat("1", c, sprintf("%s est trop facile (difficulté = %.2f) et peu discriminant (r = %.2f).", c, d, r),
                  "Presque tous les étudiants atteignent les niveaux élevés. Piste : relever l'exigence du niveau supérieur ou fusionner les niveaux inférieurs.",
                  "R1.1 — Facile et peu discriminant", sprintf("difficulté = %.2f ; r = %.2f", d, r)))
    else if (!is.na(d) && d > seuils$tct_facile)
      add(constat("1", c, sprintf("%s est trop facile (difficulté = %.2f).", c, d),
                  "Piste : rendre le niveau supérieur plus exigeant pour mieux distinguer les étudiants forts.",
                  "R1.2 — Trop facile", sprintf("difficulté = %.2f", d)))
    else if (!is.na(d) && d < seuils$tct_difficile)
      add(constat("1", c, sprintf("%s est trop difficile (difficulté = %.2f).", c, d),
                  "Piste : vérifier que la tâche permet réellement de démontrer ce critère, ou assouplir les niveaux inférieurs.",
                  "R1.3 — Trop difficile", sprintf("difficulté = %.2f", d)))
    else if (!is.na(r) && r < seuils$r_min)
      add(constat("1", c, sprintf("%s est peu lié au reste de la grille (r = %.2f).", c, r),
                  "Ce critère mesure peut-être autre chose que la compétence visée, ou ses niveaux sont appliqués de façon peu cohérente. Relisez ses descripteurs.",
                  "R1.4 — Discrimination faible", sprintf("r = %.2f", r)))
    if (!is.na(t$`Alpha si retiré`[i]) && t$`Alpha si retiré`[i] > res$tct$alpha_global + seuils$alpha_gain)
      add(constat("1", c, sprintf("Retirer %s augmenterait l'alpha (%.2f → %.2f).", c, res$tct$alpha_global, t$`Alpha si retiré`[i]),
                  "Ce critère réduit la cohérence interne. Vérifiez qu'il appartient bien à la compétence visée.",
                  "R1.5 — Alpha si retiré", sprintf("alpha = %.2f ; si retiré = %.2f", res$tct$alpha_global, t$`Alpha si retiré`[i])))
  }

  # --- Étapes 2-3 (TRI)
  tri <- res$tri
  if (!is.null(tri)) {
    par <- tri$par
    for (i in seq_len(nrow(par))) {
      c <- par$CE[i]; b <- par$b[[i]]; a <- par$a[i]
      if (a < seuils$a_min)
        add(constat("3", c, sprintf("%s discrimine peu (a = %.2f).", c, a),
                    sprintf("Ce critère est faiblement lié à « %s ». Vérifiez son rattachement à cette compétence et la clarté de ses descripteurs.", par$Compétence[i]),
                    "R3.1 — Discrimination TRI faible", sprintf("a = %.2f", a)))
      fl <- tri$drapeaux$Drapeaux[i]
      if (grepl("rapprochés|jamais le plus probable", fl))
        add(constat("3", c, sprintf("%s : certains niveaux se distinguent mal (%s).", c, fl),
                    "Deux niveaux consécutifs sont probablement décrits de façon trop semblable. Piste : reformuler les descripteurs pour mieux marquer la progression, ou fusionner ces niveaux.",
                    "R3.2 — Niveaux peu distincts", paste(sprintf("%.2f", b), collapse = " ; ")))
      if (grepl("S-X²|Infit|Outfit", fl))
        add(constat("3", c, sprintf("%s s'ajuste mal au modèle (%s).", c, fl),
                    "Les réponses à ce critère ne suivent pas le schéma attendu. Vérifiez la cohérence de son application entre correcteurs.",
                    "R3.3 — Mauvais ajustement", fl))
    }
    if (!is.null(tri$cors)) {
      h <- tri$cors[tri$cors$r > seuils$cor_max, ]
      for (i in seq_len(nrow(h)))
        add(constat("2", "Compétences", sprintf("« %s » et « %s » sont très corrélées (r = %.2f).", h$`Compétence A`[i], h$`Compétence B`[i], h$r[i]),
                    "Ces compétences ne se distinguent pas empiriquement. Envisagez de les regrouper ou de revoir leurs critères pour les différencier.",
                    "R2.1 — Compétences indistinctes", sprintf("r = %.2f", h$r[i])))
    }
    fb <- tri$theta$fiabilite
    for (i in which(fb$`Fidélité marginale` < seuils$fiabilite_min))
      add(constat("2", fb$Compétence[i], sprintf("La fidélité de « %s » est faible (%.2f).", fb$Compétence[i], fb$`Fidélité marginale`[i]),
                  "Les scores de cette compétence sont imprécis. Piste : ajouter des critères ou améliorer la discrimination des critères existants.",
                  "R2.2 — Fidélité faible", sprintf("%.2f", fb$`Fidélité marginale`[i])))
    nb <- table(struct$competences[names(tri$ajust$categories)])
    for (cp in names(nb)[nb < seuils$n_ce_min_comp])
      add(constat("2", cp, sprintf("« %s » n'est mesurée que par %d critère(s).", cp, nb[cp]),
                  "Une dimension mesurée par moins de 3 critères est mal identifiée. Piste : ajouter des critères à cette compétence.",
                  "R2.3 — Trop peu de critères", sprintf("%d CE", nb[cp])))
  }

  # --- FDI
  fdi <- res$fdi$tableau
  if (!is.null(fdi)) for (i in which(fdi$FDI == "FDI important"))
    add(constat("3", fdi$CE[i], sprintf("%s fonctionne différemment selon le groupe, à compétence égale (taille d'effet = %.2f).", fdi$CE[i], fdi$Effet[i]),
                "Vérifiez si les consignes, le correcteur ou les conditions de passation diffèrent entre groupes, et si le descripteur laisse place à des interprétations différentes.",
                "R3.4 — FDI important", sprintf("p ajusté = %.3f ; effet = %.2f", fdi$p_ajuste[i], fdi$Effet[i])))

  if (!length(out)) return(constat(character(), character(), character(), character(), character(), character()))
  do.call(rbind, out)
}
