# =============================================================================
# Assistant d'interprétation — Niveau 2 : modèle de langage (optionnel)
#   - Désactivé par défaut ; activation explicite à chaque session.
#   - N'envoie QUE des statistiques agrégées et les libellés de la grille.
#   - Budget : 10 $ US par mois pour l'ensemble de l'application.
# =============================================================================

# ---- Disponibilité ------------------------------------------------------------

llm_disponible <- function() {
  if (!requireNamespace("ellmer", quietly = TRUE))
    return(list(ok = FALSE, raison = "Le package « ellmer » n'est pas installé (install.packages(\"ellmer\"))."))
  if (CONFIG$llm$fournisseur == "anthropic" && Sys.getenv("ANTHROPIC_API_KEY") == "")
    return(list(ok = FALSE, raison = "La variable d'environnement ANTHROPIC_API_KEY n'est pas définie (voir .Renviron)."))
  list(ok = TRUE, raison = "")
}

# ---- Budget mensuel partagé -------------------------------------------------------

chemin_budget <- function() {
  dir.create(CONFIG$dossier_donnees_app, showWarnings = FALSE, recursive = TRUE)
  file.path(CONFIG$dossier_donnees_app, "budget_llm.json")
}

#' Verrou d'écriture simple (création atomique d'un dossier).
avec_verrou <- function(expr, delai = 10) {
  verrou <- paste0(chemin_budget(), ".lock")
  t0 <- Sys.time()
  while (!dir.create(verrou, showWarnings = FALSE)) {
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > delai) {
      # verrou orphelin (session interrompue) : on le libère
      unlink(verrou, recursive = TRUE)
    }
    Sys.sleep(0.1)
  }
  on.exit(unlink(verrou, recursive = TRUE), add = TRUE)
  force(expr)
}

mois_courant <- function() format(Sys.Date(), "%Y-%m")

lire_budget_brut <- function() {
  f <- chemin_budget()
  b <- if (file.exists(f)) jsonlite::read_json(f, simplifyVector = TRUE) else NULL
  if (is.null(b)) b <- list(mois = mois_courant(), depense = 0, plafond = CONFIG$llm$plafond_mensuel_usd, archives = list())
  # Remise à zéro automatique le 1er du mois (archivage du mois écoulé)
  if (!identical(b$mois, mois_courant())) {
    b$archives <- c(as.list(b$archives), list(list(mois = b$mois, depense = b$depense)))
    b$mois <- mois_courant(); b$depense <- 0
  }
  b
}

ecrire_budget <- function(b) jsonlite::write_json(b, chemin_budget(), auto_unbox = TRUE, digits = 8, pretty = TRUE)

etat_budget <- function() {
  b <- avec_verrou({ b <- lire_budget_brut(); ecrire_budget(b); b })
  plafond <- b$plafond %||% CONFIG$llm$plafond_mensuel_usd
  prochain <- seq(as.Date(paste0(b$mois, "-01")), by = "month", length.out = 2)[2]
  list(mois = b$mois, depense = b$depense, plafond = plafond, restant = max(0, plafond - b$depense),
       proportion = b$depense / plafond, reactivation = prochain)
}

ajouter_depense <- function(montant) avec_verrou({
  b <- lire_budget_brut(); b$depense <- b$depense + montant; ecrire_budget(b); b$depense
})

#' Administration (à exécuter dans la console R, sur le serveur) :
#'   source("R/config.R"); source("R/utils_donnees.R"); source("R/assistant_llm.R")
#'   admin_budget(plafond = 10)            # changer le plafond
#'   admin_budget(remettre_a_zero = TRUE)  # remettre le compteur du mois à zéro
admin_budget <- function(plafond = NULL, remettre_a_zero = FALSE) avec_verrou({
  b <- lire_budget_brut()
  if (!is.null(plafond)) b$plafond <- plafond
  if (remettre_a_zero) b$depense <- 0
  ecrire_budget(b); invisible(b)
})

cout_usd <- function(entree, sortie)
  entree / 1e6 * CONFIG$llm$prix_entree_mtok + sortie / 1e6 * CONFIG$llm$prix_sortie_mtok

#' Estimation prudente du coût avant l'appel (≈ 4 caractères par jeton ;
#' la sortie est comptée à son maximum).
estimer_cout <- function(texte) cout_usd(ceiling(nchar(texte) / 3.5) + 600, CONFIG$llm$max_jetons_sortie)

# ---- Requête ---------------------------------------------------------------------

#' Construit la requête : statistiques agrégées par CE + libellés. Aucun
#' identifiant, groupe ou réponse individuelle n'est inclus.
construire_requete <- function(struct, ce_actifs, tct, tri, fdi, regles) {
  f2 <- function(x) ifelse(is.na(x), "NA", sprintf("%.2f", x))
  blocs <- lapply(ce_actifs, function(c) {
    l <- c(sprintf("## %s — %s (compétence : %s)", c, struct$intitules[c], struct$competences[c]))
    if (!is.null(struct$descripteurs)) {
      d <- struct$descripteurs[struct$descripteurs$ce == c, ]
      if (nrow(d)) l <- c(l, "Descripteurs des niveaux :", sprintf("- Niveau %s : %s", d$code, d$descripteur))
    }
    if (!is.null(tct)) {
      t <- tct$tableau[tct$tableau$CE == c, ]
      l <- c(l, sprintf("TCT : difficulté = %s ; r item-reste = %s ; alpha si retiré = %s",
                        f2(t$Difficulté), f2(t$`r item-reste`), f2(t$`Alpha si retiré`)))
    }
    if (!is.null(tri)) {
      p <- tri$par[tri$par$CE == c, ]
      if (nrow(p)) l <- c(l, sprintf("TRI (GRM) : a = %s ; seuils b = %s ; signalements : %s",
                                     f2(p$a), paste(f2(p$b[[1]]), collapse = ", "),
                                     tri$drapeaux$Drapeaux[tri$drapeaux$CE == c] %||% "aucun"))
    }
    if (!is.null(fdi$tableau) && c %in% fdi$tableau$CE) {
      x <- fdi$tableau[fdi$tableau$CE == c, ]
      l <- c(l, sprintf("FDI selon le groupe : %s (effet = %s)", x$FDI, f2(x$Effet)))
    }
    paste(l, collapse = "\n")
  })
  niv <- paste(sprintf("%s = %s", struct$niveaux$code, struct$niveaux$intitule), collapse = " ; ")
  cst <- if (!is.null(regles) && nrow(regles)) paste("-", regles$Constat, collapse = "\n") else "(aucun)"
  paste0(
    "Grille d'évaluation descriptive. Niveaux (du plus bas au plus haut) : ", niv, "\n\n",
    paste(blocs, collapse = "\n\n"),
    "\n\nConstats de l'assistant à règles :\n", cst)
}

PROMPT_SYSTEME <- paste(
  "Tu es un spécialiste de la mesure et de l'évaluation des apprentissages.",
  "On te fournit une grille d'évaluation (échelle descriptive) : pour chaque critère (CE), ses descripteurs de niveaux",
  "et des statistiques agrégées (TCT, TRI avec un modèle à réponse graduée, FDI).",
  "Tâches : (1) repérer les descripteurs de niveaux qui se chevauchent, ne progressent pas ou sont vagues ;",
  "(2) proposer une explication plausible des signalements statistiques à partir des libellés ;",
  "(3) suggérer des reformulations concrètes. Réponds en français, de façon concise.",
  "Pour chaque suggestion, cite les indicateurs sur lesquels tu t'appuies. Ne traite que les CE qui posent problème.",
  "Tu ne décides de rien : tes propositions seront examinées par la personne enseignante.")

#' Appel au LLM. Retourne list(suggestions = data.frame, cout = num, erreur = chr).
appeler_llm <- function(requete) {
  dispo <- llm_disponible()
  if (!dispo$ok) return(list(suggestions = NULL, cout = 0, erreur = dispo$raison))
  b <- etat_budget()
  est <- estimer_cout(requete)
  if (est > b$restant)
    return(list(suggestions = NULL, cout = 0,
                erreur = sprintf("Budget mensuel insuffisant : coût estimé %.4f $ US, restant %.4f $ US.", est, b$restant)))
  res <- tryCatch({
    chat <- if (CONFIG$llm$fournisseur == "ollama")
      ellmer::chat_ollama(system_prompt = PROMPT_SYSTEME, model = CONFIG$llm$modele_ollama)
    else
      ellmer::chat_anthropic(system_prompt = PROMPT_SYSTEME, model = CONFIG$llm$modele,
                             params = ellmer::params(max_tokens = CONFIG$llm$max_jetons_sortie))
    type <- ellmer::type_object(
      suggestions = ellmer::type_array(ellmer::type_object(
        ce = ellmer::type_string("Code du critère, par exemple CE3"),
        probleme = ellmer::type_string("Problème repéré"),
        explication = ellmer::type_string("Explication plausible à partir des libellés"),
        suggestion = ellmer::type_string("Reformulation ou action proposée"),
        indicateurs = ellmer::type_string("Indicateurs statistiques utilisés"))))
    rep <- if (is.function(chat$chat_structured)) chat$chat_structured(requete, type = type)
           else chat$extract_data(requete, type = type)
    sugg <- as.data.frame(rep$suggestions)
    # Coût réel à partir des jetons consommés (repli : estimation)
    cout <- tryCatch({
      tk <- chat$get_tokens()
      ent <- sum(tk$input %||% tk$tokens[tk$role == "user"], na.rm = TRUE)
      sor <- sum(tk$output %||% tk$tokens[tk$role == "assistant"], na.rm = TRUE)
      if (CONFIG$llm$fournisseur == "ollama") 0 else cout_usd(ent, sor)
    }, error = function(e) if (CONFIG$llm$fournisseur == "ollama") 0 else est)
    list(suggestions = sugg, cout = cout, erreur = NULL)
  }, error = function(e) list(suggestions = NULL, cout = 0, erreur = paste("Appel au LLM impossible :", conditionMessage(e))))
  if (res$cout > 0) ajouter_depense(res$cout)
  res
}
