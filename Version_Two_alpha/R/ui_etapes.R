# =============================================================================
# Interface des étapes 0 à 5
# =============================================================================

TITRES_ETAPES <- c(
  "0" = "0 · Données",
  "1" = "1 · TCT",
  "2" = "2 · TRI : modèle",
  "3" = "3 · TRI : critères",
  "4" = "4 · Scores",
  "5" = "5 · Rapports")

aide <- function(...) div(class = "aide-etape", ...)

carte_interpretation <- function(id) {
  card(card_header(tagList(icon("lightbulb"), " Interprétation")),
       uiOutput(paste0("interp_", id)))
}

# ---- Étape 0 -----------------------------------------------------------------
ui_etape0 <- function() {
  tagList(
    aide(strong("Dépôt et vérification de la conformité des données. "),
         "Déposez le fichier d'observations (Excel, ODS ou CSV). L'application en vérifie la structure et ",
         "signale tous les cas problèmes, côté étudiants comme côté critères. ",
         strong("Rien n'est retiré sans votre confirmation"), " : par défaut, tous les cas sont conservés."),
    layout_columns(col_widths = c(4, 8),
      card(card_header("Dépôt des données"),
           fileInput("fichier", NULL, accept = c(".xlsx", ".xls", ".ods", ".csv"),
                     buttonLabel = "Parcourir…", placeholder = "Aucun fichier"),
           downloadLink("dl_gabarit", tagList(icon("file-excel"), " Télécharger le gabarit")),
           br(), br(),
           uiOutput("ui_lettres"),
           radioButtons("strategie_na", "Données manquantes",
                        c("Conserver en NA (recommandé pour la TRI)" = "conserver",
                          "Imputer par la médiane du critère" = "imputer_mediane")),
           hr(),
           uiOutput("ui_validation0")),
      card(card_header("Rapport de structure de l'échelle descriptive"),
           uiOutput("erreur_lecture"),
           layout_columns(col_widths = c(5, 7),
                          tableOutput("tab_structure"),
                          div(p(strong("Critères et compétences"), " — la colonne Compétence est modifiable (double-clic)."),
                              DT::DTOutput("tab_grille"))))),
    card(card_header("Diagnostic de qualité de l'échelle : distribution des niveaux par critère"),
         DT::DTOutput("tab_distribution")),
    layout_columns(col_widths = c(7, 5),
      card(card_header(tagList("🚩 Cas problèmes (données actives)")),
           p("Sélectionnez des lignes puis cliquez sur « Exclure… ». Une confirmation nommant chaque cas vous sera demandée.",
             "Les nouveaux cas apparus après une exclusion sont signalés à leur tour."),
           DT::DTOutput("tab_cas"),
           actionButton("exclure", "Exclure la sélection…", icon = icon("user-minus"), class = "btn-outline-danger mt-2")),
      card(card_header("Exclusions confirmées"),
           DT::DTOutput("tab_exclus"),
           actionButton("reintegrer", "Réintégrer la sélection", icon = icon("rotate-left"), class = "btn-outline-secondary mt-2"),
           hr(),
           downloadButton("dl_donnees_prep", "Données préparées (Excel)", class = "btn-sm"))),
    carte_interpretation("0"))
}

# ---- Étape 1 -----------------------------------------------------------------
ui_etape1 <- function() {
  tagList(
    aide(strong("Qualité de la tâche et de la grille selon la théorie classique des tests. "),
         "La difficulté est la moyenne du critère rapportée au niveau maximal (0 = très difficile, 1 = très facile). ",
         "La corrélation item-reste mesure à quel point le critère va dans le même sens que le reste de la grille."),
    uiOutput("alerte_1"),
    actionButton("lancer_tct", "Lancer l'analyse TCT", icon = icon("play"), class = "btn-primary mb-3"),
    layout_columns(col_widths = c(4, 8),
      card(card_header("Cohérence interne (alpha de Cronbach)"), tableOutput("tab_alpha")),
      card(card_header("Bilan TCT"), uiOutput("bilan_tct"))),
    card(card_header("Tableau TCT par critère"), DT::DTOutput("tab_tct")),
    layout_columns(col_widths = c(7, 5),
      card(card_header("Corrélations entre critères d'une même compétence"),
           selectInput("methode_cor", "Méthode", METHODES_COR, width = "100%"),
           uiOutput("cor_ce")),
      card(card_header("Corrélations entre compétences (scores observés)"),
           uiOutput("cor_comp"),
           p(class = "small text-muted",
             "Scores en % par compétence. La corrélation corrigée pour l'atténuation divise r par la racine du produit des alphas : ",
             "une valeur proche de 1 suggère que les deux compétences ne se distinguent pas. ",
             "Les corrélations latentes (modèle TRI) sont présentées à l'étape 2."))),
    carte_interpretation("1"))
}

# ---- Étape 2 -----------------------------------------------------------------
ui_etape2 <- function() {
  tagList(
    aide(strong("Modèle à réponse graduée (GRM), une dimension par compétence. "),
         "Chaque critère a une discrimination (a) et un seuil (b) entre chaque paire de niveaux consécutifs. ",
         "Les compétences sont corrélées entre elles. L'estimation peut prendre de quelques secondes à quelques minutes."),
    uiOutput("alerte_2"),
    layout_columns(col_widths = c(4, 8),
      card(radioButtons("structure_tri", "Structure du modèle",
                        c("Une dimension par compétence" = "multi", "Unidimensionnelle" = "uni")),
           actionButton("lancer_tri", "Lancer l'analyse TRI", icon = icon("play"), class = "btn-primary"),
           br(),
           actionButton("comparer_uni", "Comparer avec le modèle unidimensionnel", class = "btn-outline-secondary btn-sm")),
      card(card_header("Garde-fous du modèle"), uiOutput("drapeaux_modele"))),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Fidélité marginale par compétence"), tableOutput("tab_fiabilite")),
      card(card_header("Corrélations entre compétences"), tableOutput("tab_cors"))),
    card(card_header("Paramètres des critères (SE et IC à 95 %)"), DT::DTOutput("tab_param"),
         p(class = "small text-muted", "SE(b) approximées par la méthode delta à partir de a et d.")),
    layout_columns(col_widths = c(7, 5),
      card(card_header("Ajustement des critères (S-X² et Infit/Outfit)"), DT::DTOutput("tab_fit"), uiOutput("note_fit")),
      card(card_header("Ajustement global"), tableOutput("tab_global"),
           actionButton("calculer_m2", "Calculer M2, RMSEA, CFI et TLI (≈ 1 min)", class = "btn-outline-secondary btn-sm"),
           tableOutput("tab_comparaison"))),
    card(card_header("Information par compétence"), plotOutput("plot_info", height = 320)),
    carte_interpretation("2"))
}

# ---- Étape 3 -----------------------------------------------------------------
ui_etape3 <- function() {
  tagList(
    aide(strong("Qualité de chaque critère. "),
         "Les courbes caractéristiques montrent la probabilité de chaque niveau selon la compétence (θ) de l'étudiant. ",
         "Dans le GRM, les seuils sont toujours ordonnés : un problème de progression se voit plutôt par des seuils ",
         "trop rapprochés ou un niveau qui n'est jamais le plus probable."),
    uiOutput("alerte_3b"), uiOutput("alerte_3"),
    layout_columns(col_widths = c(3, 9),
      card(uiOutput("ui_choix_ce"), uiOutput("resume_ce")),
      card(card_header("Courbes caractéristiques et information"), plotOutput("plot_cci", height = 360))),
    card(card_header("🚩 Analyse des critères problématiques"), DT::DTOutput("tab_drapeaux_items")),
    uiOutput("ui_fdi"),
    carte_interpretation("3"),
    uiOutput("ui_llm_3"))
}

# ---- Étape 4 -----------------------------------------------------------------
ui_etape4 <- function() {
  tagList(
    aide(strong("Scores des étudiants. "),
         "Choisissez les formats de scores désirés, puis validez-les pour passer aux rapports."),
    uiOutput("alerte_4"),
    layout_columns(col_widths = c(4, 8),
      card(checkboxGroupInput("formats", "Formats de scores", FORMATS_SCORES,
                              selected = c("brut", "pct", "comp", "theta")),
           uiOutput("ui_filtre_groupe"),
           actionButton("valider_scores", "Valider les scores", icon = icon("check"), class = "btn-primary")),
      card(card_header("Heatmap étudiants × critères (triés par score)"), plotOutput("plot_heatmap", height = 520))),
    card(card_header("Scores"), DT::DTOutput("tab_scores")))
}

# ---- Étape 5 -----------------------------------------------------------------
ui_etape5 <- function() {
  tagList(
    uiOutput("alerte_5"),
    navset_card_tab(id = "onglets5",
      nav_panel("5.1 Rapport sur la qualité",
        aide("Synthèse de tous les signalements et recommandations de révision. ",
             "Vous pouvez revenir en arrière (boucles de rétroaction) ou produire les rapports."),
        layout_columns(col_widths = c(4, 4, 4),
          actionButton("retour_depot", "Déposer un fichier corrigé", icon = icon("upload"), class = "btn-outline-primary"),
          actionButton("retour_conformite", "Revoir les décisions de conformité", icon = icon("list-check"), class = "btn-outline-primary"),
          actionButton("retour_analyses", "Revoir les analyses", icon = icon("chart-line"), class = "btn-outline-primary")),
        h5(class = "mt-3", "Recommandations de révision de la tâche et de la grille"),
        DT::DTOutput("tab_synthese_regles"),
        uiOutput("ui_llm_5"),
        h5(class = "mt-3", "Décisions prises (journal)"), DT::DTOutput("tab_journal"),
        h5(class = "mt-3", "Signalements par étape"), uiOutput("synthese_drapeaux")),
      nav_panel("5.2 Rapport enseignant",
        layout_columns(col_widths = c(5, 7),
          card(checkboxGroupInput("elements_rapport", "Éléments à inclure",
                 c("Structure de l'ED" = "structure", "Rapport sur la qualité et recommandations" = "qualite",
                   "Bilan TCT" = "tct", "Résultats TRI" = "tri", "Courbes caractéristiques (CCI)" = "cci",
                   "Critères problématiques" = "items", "FDI par groupe" = "fdi", "Heatmap" = "heatmap",
                   "Scores" = "scores"),
                 selected = c("structure", "qualite", "tct", "tri", "items", "fdi")),
               radioButtons("format_rapport", "Format", c("PDF" = "pdf", "HTML" = "html"), inline = TRUE),
               downloadButton("dl_rapport", "Générer le rapport", class = "btn-primary")),
          card(card_header("Fichier de résultats"),
               p("Feuilles : Données préparées, Structure, Décisions, TCT, Alpha, Paramètres TRI, Ajustement, Scores étudiants, FDI (si groupes), Assistant."),
               downloadButton("dl_xlsx", "Fichier XLSX"), downloadButton("dl_ods", "Fichier ODS")))),
      nav_panel("5.3 Rapports étudiants",
        layout_columns(col_widths = c(4, 8),
          card(textInput("titre_etudiant", "Titre du rapport", "Rapport de résultats"),
               checkboxGroupInput("formats_etudiant", "Résultats par compétence",
                                  c("Score brut" = "brut", "Pourcentage" = "pct", "Score TRI sur 100" = "theta"),
                                  selected = c("brut", "pct")),
               checkboxInput("position_groupe", "Situer l'étudiant par rapport à la médiane de son groupe", FALSE),
               radioButtons("format_etudiant", "Format", c("HTML (rapide)" = "html", "PDF (plus lent)" = "pdf"), inline = TRUE),
               uiOutput("ui_exclus_rapport"),
               downloadButton("dl_etudiants", "Générer tous les rapports (ZIP)", class = "btn-primary")),
          card(card_header("Aperçu"), uiOutput("ui_choix_apercu"), uiOutput("apercu_etudiant"))))))
}
