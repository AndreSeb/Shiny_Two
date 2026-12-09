# =============================================================================
# Configuration générale — Version_Two_alpha
# =============================================================================

CONFIG <- list(
  version = "Version_Two_alpha",

  # --- Assistant d'interprétation, niveau 2 (LLM) ---------------------------
  llm = list(
    fournisseur        = "anthropic",          # "anthropic" ou "ollama"
    modele             = "claude-haiku-5-5",   # Claude Haiku 5.5
    modele_ollama      = "llama3.1",           # repli local (si fournisseur = "ollama")
    # Tarifs Claude Haiku 5.5 (USD par million de jetons, requêtes < 100 000 jetons)
    prix_entree_mtok   = 0.10,
    prix_sortie_mtok   = 0.50,
    max_jetons_sortie  = 8000,               # inclut la réflexion du modèle
    plafond_mensuel_usd = 10,                  # pour l'ensemble de l'application
    seuil_alerte       = 0.80                  # avertissement à 80 % du budget
  ),

  # --- Fichier partagé du budget (commun à toutes les sessions) --------------
  dossier_donnees_app = "donnees_app"
)

# Seuils par défaut des drapeaux (modifiables dans l'application : ⚙ Réglages)
SEUILS_DEFAUT <- list(
  # Étape 0
  manquants_etud   = 0.20,  # taux de manquants max. par étudiant
  manquants_ce     = 0.20,  # taux de manquants max. par critère
  niveau_rare      = 5,     # effectif min. d'un niveau dans un CE
  # Étape 1 (TCT)
  tct_facile       = 0.90,  # difficulté > seuil : trop facile
  tct_difficile    = 0.20,  # difficulté < seuil : trop difficile
  r_min            = 0.20,  # corrélation item-reste corrigée min.
  alpha_gain       = 0.01,  # gain d'alpha si retiré jugé notable
  # Étapes 2-3 (TRI)
  a_min            = 0.65,  # discrimination min.
  ecart_b_min      = 0.30,  # écart min. entre seuils consécutifs
  b_extreme        = 2.50,  # |b| au-delà duquel tous les seuils sont extrêmes
  infit_min        = 0.70,
  infit_max        = 1.30,
  p_sx2            = 0.05,  # p ajustée (BH) du S-X2
  n_ce_min_comp    = 3,     # nb min. de CE par compétence
  cor_max          = 0.90,  # corrélation max. entre compétences
  fiabilite_min    = 0.70,  # fidélité marginale min. par compétence
  # FDI
  n_groupe_min     = 100,   # effectif min. par groupe
  dif_effet_min    = 0.10   # taille d'effet (proportion de l'échelle) jugée importante
)

# Libellés lisibles des seuils (fenêtre ⚙ Réglages)
LIBELLES_SEUILS <- c(
  manquants_etud = "Étape 0 — Taux max. de manquants par étudiant",
  manquants_ce   = "Étape 0 — Taux max. de manquants par critère",
  niveau_rare    = "Étape 0 — Effectif min. d'un niveau dans un critère",
  tct_facile     = "TCT — Difficulté au-dessus de laquelle un CE est trop facile",
  tct_difficile  = "TCT — Difficulté au-dessous de laquelle un CE est trop difficile",
  r_min          = "TCT — Corrélation item-reste minimale",
  alpha_gain     = "TCT — Gain d'alpha (si retiré) jugé notable",
  a_min          = "TRI — Discrimination (a) minimale",
  ecart_b_min    = "TRI — Écart minimal entre seuils consécutifs",
  b_extreme      = "TRI — |b| extrême (tous les seuils au-delà)",
  infit_min      = "TRI — Infit/Outfit minimal",
  infit_max      = "TRI — Infit/Outfit maximal",
  p_sx2          = "TRI — Seuil de p ajusté (S-X²)",
  n_ce_min_comp  = "TRI — Nombre min. de CE par compétence",
  cor_max        = "TRI — Corrélation max. entre compétences",
  fiabilite_min  = "TRI — Fidélité marginale minimale",
  n_groupe_min   = "FDI — Effectif min. par groupe",
  dif_effet_min  = "FDI — Taille d'effet jugée importante"
)
