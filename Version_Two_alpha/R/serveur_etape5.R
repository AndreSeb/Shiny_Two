# =============================================================================
# Serveur — Étape 5 : rapport sur la qualité, rapport enseignant, rapports étudiants
# (exécuté dans l'environnement de la session : voir app.R)
# =============================================================================

serveur_etape5 <- function() {

  # Toutes les informations nécessaires aux rapports
  env_session <- parent.env(environment())
  env_session$R_complet <- R_complet <- reactive({
    req(rv$rec)
    t <- if (tri_ok()) tri_complet() else NULL
    if (!is.null(t)) {
      t$ajust_info <- list(D = t$ajust$D, methode = t$ajust$methode, converge = t$ajust$converge)
      t$categories <- t$ajust$categories
    }
    list(version = CONFIG$version, fichier = rv$fichier$name %||% "",
         struct = rv$struct, da = da(),
         structure = rapport_structure(rv$struct, rv$rec),
         grille = tableau_grille(rv$struct),
         distribution = distribution_niveaux(rv$rec$mat[lignes_actives(), ce_actifs(), drop = FALSE], rv$struct),
         cas = cas(), journal = rv$journal,
         tct = if (tct_ok()) tct() else NULL,
         cor_ce = if (tct_ok()) cor_ce() else NULL,
         cor_comp = if (tct_ok()) cor_comp() else NULL,
         methode_cor = names(METHODES_COR)[METHODES_COR == (input$methode_cor %||% "polychorique")],
         tri = t, fdi = if (fdi_ok()) fdi() else NULL,
         regles = regles(), llm = rv$llm,
         scores = calculer_scores(da(), rv$struct, if (tri_ok()) rv$tri$theta else NULL, rv$formats_valides %||% c("brut", "pct")),
         donnees_preparees = donnees_preparees_df())
  })

  output$alerte_5 <- renderUI({
    s <- etats()$etat
    if (any(s[c("1", "2", "3", "4")] != "fait"))
      div(class = "alerte-recalcul", icon("rotate"),
          " Certaines étapes ne sont plus à jour. Les rapports finaux ne peuvent être produits qu'après les avoir relancées.")
  })
  rapports_permis <- reactive(all(etats()$etat[c("1", "2", "3", "4")] == "fait"))

  # ---- 5.1 Rapport sur la qualité -------------------------------------------------
  observeEvent(input$retour_depot, {
    rv$etape <- "0"
    showNotification("Déposez le fichier corrigé à l'étape 0. Les étapes suivantes seront marquées « à recalculer ».", duration = 8)
  })
  observeEvent(input$retour_conformite, rv$etape <- "0")
  observeEvent(input$retour_analyses, rv$etape <- "2")

  output$tab_synthese_regles <- DT::renderDT({
    r <- regles()
    DT::datatable(r[, c("Étape", "Cible", "Constat", "Piste", "Règle")], rownames = FALSE, selection = "none",
                  options = list(pageLength = 10, language = DT_FR))
  })
  output$tab_journal <- DT::renderDT({
    DT::datatable(rv$journal, rownames = FALSE, selection = "none", options = list(pageLength = 10, order = list(list(0, "desc")), language = DT_FR))
  })
  output$synthese_drapeaux <- renderUI({
    R <- R_complet()
    items <- list(
      tags$li(sprintf("Étape 0 : %d cas problème(s) conservé(s), %d étudiant(s) et %d critère(s) exclu(s).",
                      nrow(R$cas), length(rv$exclus_lignes), length(rv$exclus_ce))),
      if (!is.null(R$tct)) tags$li(sprintf("Étape 1 (TCT) : %d critère(s) signalé(s) ; alpha global = %.2f.", R$tct$n_drapeaux, R$tct$alpha_global)),
      if (!is.null(R$tri)) tags$li(sprintf("Étape 2 (modèle) : %d signalement(s).", length(R$tri$drapeaux_modele))),
      if (!is.null(R$tri)) tags$li(sprintf("Étape 3 (critères) : %d critère(s) signalé(s).", sum(R$tri$drapeaux$Drapeaux != ""))),
      if (!is.null(R$fdi$tableau)) tags$li(sprintf("FDI : %d critère(s) avec un FDI important.", sum(R$fdi$tableau$FDI == "FDI important"))))
    tags$ul(items)
  })

  # ---- 5.2 Rapport enseignant et fichiers --------------------------------------------
  output$dl_rapport <- downloadHandler(
    filename = function() paste0("rapport_enseignant_", format(Sys.Date(), "%Y%m%d"), ".", input$format_rapport),
    content = function(f) {
      if (!rapports_permis()) stop("Des étapes sont à recalculer.")
      withProgress(message = "Génération du rapport…", value = 0.3, {
        r <- tryCatch(generer_rapport_enseignant(R_complet(), input$elements_rapport, input$format_rapport, f),
                      error = function(e) e)
      })
      if (inherits(r, "error")) {
        showNotification(paste("Échec de la génération :", conditionMessage(r),
                               if (input$format_rapport == "pdf") "— essayez le format HTML." else ""),
                         type = "error", duration = 15)
        stop(r)
      }
      journaliser("Rapport enseignant généré", "", toupper(input$format_rapport))
    })
  output$dl_xlsx <- downloadHandler(
    filename = function() paste0("resultats_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
    content = function(f) exporter_xlsx(R_complet(), f))
  output$dl_ods <- downloadHandler(
    filename = function() paste0("resultats_", format(Sys.Date(), "%Y%m%d"), ".ods"),
    content = function(f) exporter_ods(R_complet(), f))

  # ---- 5.3 Rapports étudiants ------------------------------------------------------
  options_etudiant <- reactive(list(titre = input$titre_etudiant, formats = input$formats_etudiant,
                                    position = input$position_groupe))
  output$ui_choix_apercu <- renderUI({
    d <- da()
    selectInput("etudiant_apercu", "Étudiant", setNames(seq_along(d$ids), sprintf("%s (ligne %d)", d$ids, d$lignes)))
  })
  output$apercu_etudiant <- renderUI({
    req(input$etudiant_apercu)
    html_etudiant(contenu_etudiant(as.integer(input$etudiant_apercu), R_complet(), options_etudiant()))
  })
  output$ui_exclus_rapport <- renderUI({
    n <- length(rv$exclus_lignes)
    if (n) tagList(p(class = "small", sprintf("%d étudiant(s) exclu(s) de l'analyse ne reçoivent pas de rapport par défaut : %s.",
                                             n, paste(rv$rec$ids[rv$exclus_lignes], collapse = ", "))),
                   checkboxInput("rapport_exclus", "Leur produire un rapport limité aux niveaux obtenus", FALSE))
  })
  output$dl_etudiants <- downloadHandler(
    filename = function() paste0("rapports_etudiants_", format(Sys.Date(), "%Y%m%d"), ".zip"),
    content = function(f) {
      if (!rapports_permis()) stop("Des étapes sont à recalculer.")
      R <- R_complet(); op <- options_etudiant()
      n <- nrow(R$da$mat)
      withProgress(message = "Génération des rapports étudiants…", value = 0, {
        tmpzip <- tempfile(fileext = ".zip")
        generer_rapports_etudiants(R, seq_len(n), op, input$format_etudiant, tmpzip,
                                   progression = function(k, tot) setProgress(k / tot, detail = sprintf("%d / %d", k, tot)))
        if (isTRUE(input$rapport_exclus) && length(rv$exclus_lignes)) {
          R2 <- R; R2$da <- donnees_actives(rv$rec, rv$exclus_lignes, ce_actifs(), "conserver")
          op2 <- op; op2$formats <- character(); op2$position <- FALSE; op2$exclu <- TRUE
          tmp2 <- tempfile(fileext = ".zip")
          generer_rapports_etudiants(R2, seq_along(rv$exclus_lignes), op2, input$format_etudiant, tmp2)
          d <- tempfile(); dir.create(d)
          utils::unzip(tmpzip, exdir = d); utils::unzip(tmp2, exdir = file.path(d, "exclus"))
          tmpzip <- tempfile(fileext = ".zip")
          zip::zip(tmpzip, files = list.files(d, recursive = TRUE), root = d)
        }
        file.copy(tmpzip, f)
      })
      journaliser("Rapports étudiants générés", "", sprintf("%d rapport(s), format %s", n, toupper(input$format_etudiant)))
    })
}
