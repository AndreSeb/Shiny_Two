# =============================================================================
# Serveur — Étapes 1 (TCT), 2 et 3 (TRI, FDI) et 4 (scores)
# (exécuté dans l'environnement de la session : voir app.R)
# =============================================================================

serveur_etapes1a4 <- function() {
  env_session <- parent.env(environment())
  fmt <- function(df, digits = 3) {
    for (j in seq_along(df)) if (is.numeric(df[[j]])) df[[j]] <- round(df[[j]], digits)
    df
  }

  # ===========================================================================
  # Étape 1 — TCT
  # ===========================================================================
  env_session$lancer_tct <- function() {
    rv$tct_mat <- da()$mat
    rv$tct_version <- rv$version
    journaliser("Analyse TCT", "", sprintf("%d étudiants, %d critères", nrow(da()$mat), ncol(da()$mat)))
  }
  # Les résultats TCT portent sur les données figées au lancement (jamais recalculés en silence)
  env_session$tct <- reactive({
    req(rv$tct_mat)
    analyse_tct(rv$tct_mat, rv$struct$competences, rv$struct$K, rv$seuils)
  })
  observeEvent(input$lancer_tct, if (prealable_ok(1)) lancer_tct())

  output$tab_alpha <- renderTable(fmt(tct()$alpha, 2))

  # Corrélations (données figées au lancement de la TCT)
  env_session$cor_ce <- reactive({
    req(rv$tct_mat)
    correlations_ce(rv$tct_mat, rv$struct$competences, input$methode_cor %||% "polychorique")
  })
  env_session$cor_comp <- reactive({
    req(rv$tct_mat)
    correlations_comp(rv$tct_mat, rv$struct$competences, rv$struct$K,
                      if (identical(input$methode_cor, "spearman")) "spearman" else "pearson")
  })
  output$cor_ce <- renderUI({
    cc <- cor_ce()
    tagList(lapply(names(cc), function(cp) tagList(
      h6(class = "mt-2", cp),
      if (is.null(cc[[cp]]$r)) p(class = "text-muted small", cc[[cp]]$note)
      else tagList(html_matrice_cor(cc[[cp]]$r),
                   if (!is.null(cc[[cp]]$note)) p(class = "small text-muted", cc[[cp]]$note)))))
  })
  output$cor_comp <- renderUI({
    cc <- cor_comp()
    if (is.null(cc)) return(p(class = "text-muted", "Une seule compétence : pas de corrélation à calculer."))
    tagList(p(class = "small", "Méthode : ", if (cc$methode == "spearman") "Spearman" else "Pearson"),
            html_matrice_cor(cc$matrice),
            tableau_html(fmt(cc$tableau, 2)))
  })
  output$bilan_tct <- renderUI({
    t <- tct()$tableau
    f <- t[t$Drapeaux != "", ]
    if (!nrow(f)) return(p(icon("circle-check"), " Aucun critère signalé."))
    tagList(p(sprintf("%d critère(s) signalé(s) 🚩 :", nrow(f))),
            tags$ul(lapply(seq_len(nrow(f)), function(i) tags$li(strong(f$CE[i]), " : ", f$Drapeaux[i]))))
  })
  output$tab_tct <- DT::renderDT({
    t <- fmt(tct()$tableau, 3)
    DT::datatable(t, rownames = FALSE, selection = "none",
                  options = list(dom = "t", pageLength = 100, language = DT_FR)) |>
      DT::formatStyle("Drapeaux", target = "row", backgroundColor = DT::styleEqual("", "white", default = "#fff4e0"))
  })

  # ===========================================================================
  # Étape 2 — TRI
  # ===========================================================================
  env_session$lancer_tri <- function() {
    m <- da()$mat
    pre <- prealables_tri(m)
    if (length(pre)) {
      showModal(modalDialog(title = "La TRI ne peut pas être estimée",
        tags$ul(lapply(pre, tags$li)),
        p("Rien n'a été retiré automatiquement. Retournez à l'étape 0 pour décider s'il faut exclure ces cas (avec confirmation)."),
        footer = tagList(modalButton("Fermer"), actionButton("vers_etape0", "Aller à l'étape 0", class = "btn-primary"))))
      return(FALSE)
    }
    ok <- withProgress(message = "Estimation du modèle GRM…", value = 0.1, {
      aj <- tryCatch(ajuster_grm(m, rv$struct$competences, input$structure_tri %||% "multi"),
                     error = function(e) e)
      if (inherits(aj, "error")) {
        showModal(modalDialog(title = "Échec de l'estimation",
          p(conditionMessage(aj)),
          p("Rien n'a été retiré. Pistes : vérifier les cas problèmes de l'étape 0, choisir la structure unidimensionnelle, ou réduire le nombre de dimensions.")))
        return(FALSE)
      }
      incProgress(0.4, message = "Paramètres et ajustement…")
      par <- parametres_items(aj, rv$struct$competences)
      fit <- ajustement_items(aj, m, rv$struct$competences)
      incProgress(0.2, message = "Ajustement global et scores…")
      rv$tri <- list(ajust = aj, mat = m, par = par, fit = fit,
                     cors = correlations_competences(aj), global = ajustement_global(aj),
                     theta = scores_theta(aj), comparaison = NULL)
      rv$tri_version <- rv$version
      TRUE
    })
    if (isTRUE(ok)) {
      journaliser("Analyse TRI", "", sprintf("GRM, %s, %d dimension(s), méthode %s, convergence : %s",
                                             if (rv$tri$ajust$D > 1) "une dimension par compétence" else "unidimensionnel",
                                             rv$tri$ajust$D, rv$tri$ajust$methode, if (rv$tri$ajust$converge) "oui" else "non"))
      if (!rv$tri$ajust$converge) showNotification("Le modèle n'a pas convergé : interprétez les résultats avec prudence.", type = "warning", duration = 10)
    }
    isTRUE(ok)
  }
  observeEvent(input$lancer_tri, if (prealable_ok(2)) lancer_tri())
  observeEvent(input$vers_etape0, { removeModal(); rv$etape <- "0" })

  observeEvent(input$comparer_uni, {
    req(tri_ok())
    if (rv$tri$ajust$D < 2) { showNotification("Le modèle est déjà unidimensionnel.", type = "message"); return() }
    withProgress(message = "Estimation du modèle unidimensionnel…", {
      cmp <- tryCatch(comparer_uni_multi(rv$tri$mat, rv$struct$competences, rv$tri$ajust), error = function(e) NULL)
    })
    if (is.null(cmp)) showNotification("Comparaison impossible.", type = "error")
    else { rv$tri$comparaison <- cmp; journaliser("Comparaison uni/multidimensionnel", "", sprintf("p = %.4f", cmp$p[2])) }
  })

  observeEvent(input$calculer_m2, {
    req(tri_ok())
    withProgress(message = "Calcul de M2 et des indices associés…", value = 0.3, {
      g <- ajustement_global(rv$tri$ajust, calculer_m2 = TRUE)
    })
    if (!"M2" %in% g$Indice) showNotification("M2 non calculable pour ce modèle.", type = "warning")
    rv$tri$global <- g
  })

  output$drapeaux_modele <- renderUI({
    t <- tri_complet()
    if (!length(t$drapeaux_modele)) return(p(icon("circle-check"), " Aucun signalement sur le modèle."))
    tags$ul(lapply(t$drapeaux_modele, function(x) tags$li("🚩 ", x)))
  })
  output$tab_fiabilite <- renderTable(fmt(tri_complet()$theta$fiabilite, 3))
  output$tab_cors <- renderTable({
    c <- tri_complet()$cors
    if (is.null(c)) data.frame(Note = "Modèle unidimensionnel : pas de corrélation entre compétences.") else fmt(c, 3)
  })
  output$tab_param <- DT::renderDT({
    DT::datatable(fmt(tableau_parametres(tri_complet()$par), 3), rownames = FALSE, selection = "none",
                  options = list(dom = "t", pageLength = 100, scrollX = TRUE, language = DT_FR))
  })
  output$tab_fit <- DT::renderDT({
    f <- tri_complet()$fit$tableau; req(f)
    DT::datatable(fmt(f, 3), rownames = FALSE, selection = "none",
                  options = list(dom = "t", pageLength = 100, language = DT_FR))
  })
  output$note_fit <- renderUI({
    n <- tri_complet()$fit$note
    tagList(p(class = "small text-muted", "S-X² : p ajustées (Benjamini-Hochberg). Infit/Outfit : seuils issus de la tradition Rasch, à lire avec prudence dans le GRM."),
            if (!is.null(n)) p(class = "small text-muted", n))
  })
  output$tab_global <- renderTable(fmt(tri_complet()$global, 3))
  output$tab_comparaison <- renderTable({ req(tri_complet()$comparaison); fmt(tri_complet()$comparaison, 3) })
  output$plot_info <- renderPlot({
    ggplot(information_competences(tri_complet()$par), aes(theta, info, colour = Compétence)) +
      geom_line(linewidth = 1) + labs(x = "θ", y = "Information") + theme_minimal(base_size = 13)
  })

  # ===========================================================================
  # Étape 3 — Critères (CCI, drapeaux, FDI)
  # ===========================================================================
  output$alerte_3 <- renderUI({
    if (!is.null(rv$fdi) && !fdi_ok())
      div(class = "alerte-recalcul", icon("rotate"), " Les résultats FDI ne sont plus à jour : relancez l'analyse FDI.")
  })
  output$ui_choix_ce <- renderUI({
    p <- tri_complet()$par
    choix <- split(p$CE, p$Compétence)
    selectInput("ce_choisi", "Critère", choix, selected = isolate(input$ce_choisi))
  })
  output$resume_ce <- renderUI({
    req(input$ce_choisi)
    t <- tri_complet(); i <- match(input$ce_choisi, t$par$CE); req(!is.na(i))
    d <- t$drapeaux$Drapeaux[i]
    tagList(p(strong(rv$struct$intitules[input$ce_choisi])),
            p(sprintf("a = %.2f", t$par$a[i]), br(), "b = ", paste(sprintf("%.2f", t$par$b[[i]]), collapse = " ; ")),
            if (d != "") div(class = "alert alert-warning small", "🚩 ", d) else p(icon("circle-check"), " Aucun signalement."))
  })
  output$plot_cci <- renderPlot({
    req(input$ce_choisi)
    t <- tri_complet(); i <- match(input$ce_choisi, t$par$CE); req(!is.na(i))
    cb <- courbes_item(t$par[i, ], t$ajust$categories[[i]], rv$struct$niveaux)
    pr <- cb$prob; pr$panneau <- "Probabilité de chaque niveau"
    inf <- cb$info; inf$panneau <- "Information du critère"
    ggplot() +
      geom_line(data = pr, aes(theta, p, colour = niveau), linewidth = 1) +
      geom_line(data = inf, aes(theta, info), linewidth = 1, colour = "grey30") +
      facet_wrap(~panneau, ncol = 1, scales = "free_y") +
      labs(x = paste0("θ (", t$par$Compétence[i], ")"), y = NULL, colour = "Niveau") +
      theme_minimal(base_size = 13)
  })
  output$tab_drapeaux_items <- DT::renderDT({
    d <- tri_complet()$drapeaux
    DT::datatable(d, rownames = FALSE, selection = "none", options = list(dom = "t", pageLength = 100, language = DT_FR)) |>
      DT::formatStyle("Drapeaux", target = "row", backgroundColor = DT::styleEqual("", "white", default = "#fff4e0"))
  })

  # ---- FDI ---------------------------------------------------------------------
  env_session$lancer_fdi <- function() {
    m <- rv$tri$mat
    n_ce <- ncol(m)
    withProgress(message = "Analyse FDI selon le groupe…", value = 0, {
      res <- tryCatch(suppressWarnings(analyse_fdi(m, da()$groupes, rv$struct$competences, rv$struct$niveaux, rv$seuils,
                                                  progression = function(c) incProgress(1 / n_ce, detail = c))),
                      error = function(e) e)
    })
    if (inherits(res, "error")) { showNotification(paste("FDI impossible :", conditionMessage(res)), type = "error"); return(FALSE) }
    rv$fdi <- res; rv$fdi_version <- rv$version
    journaliser("Analyse FDI", "", sprintf("%d groupes", length(res$tailles)))
    TRUE
  }
  observeEvent(input$lancer_fdi, if (prealable_ok(3)) lancer_fdi())

  output$ui_fdi <- renderUI({
    if (!a_groupes())
      return(card(card_header("Fonctionnement différentiel des items (FDI) selon le groupe"),
                  p(class = "text-muted", "Aucun groupe n'a été identifié à l'étape 0 (colonne « Groupe » absente ou un seul groupe) : l'analyse FDI est masquée.")))
    card(card_header("Fonctionnement différentiel des items (FDI) selon le groupe"),
         p("Un critère présente un FDI s'il fonctionne différemment selon le groupe pour des étudiants de même compétence. ",
           "Les critères présentant un FDI sont signalés, jamais retirés."),
         actionButton("lancer_fdi", "Lancer l'analyse FDI", icon = icon("play"), class = "btn-primary mb-2"),
         uiOutput("fdi_alertes"),
         layout_columns(col_widths = c(7, 5), DT::DTOutput("tab_fdi"), plotOutput("plot_fdi", height = 300)),
         tableOutput("tab_fdi_paires"))
  })
  output$fdi_alertes <- renderUI({
    f <- fdi()
    tagList(p(strong("Effectifs : "), paste(names(f$tailles), f$tailles, sep = " = ", collapse = " ; ")),
            if (length(f$alertes)) tags$ul(lapply(f$alertes, function(x) tags$li("🚩 ", x))))
  })
  output$tab_fdi <- DT::renderDT({
    t <- fdi()$tableau; req(t)
    DT::datatable(fmt(t, 3), rownames = FALSE, selection = "none", options = list(dom = "t", pageLength = 100, language = DT_FR)) |>
      DT::formatStyle("FDI", target = "row", backgroundColor = DT::styleEqual("FDI important", "#fde2e2"))
  })
  output$plot_fdi <- renderPlot({
    req(input$ce_choisi); cb <- fdi()$courbes[[input$ce_choisi]]; req(cb)
    ggplot(cb, aes(theta, score, colour = groupe)) + geom_line(linewidth = 1) +
      labs(x = "θ", y = "Score attendu", colour = "Groupe", title = paste("Scores attendus par groupe —", input$ce_choisi)) +
      theme_minimal(base_size = 12)
  })
  output$tab_fdi_paires <- renderTable({ req(fdi()$paires); fmt(fdi()$paires, 4) })

  # ===========================================================================
  # Étape 4 — Scores
  # ===========================================================================
  output$ui_filtre_groupe <- renderUI({
    if (a_groupes()) selectInput("filtre_groupe", "Groupe affiché", c("Tous", sort(unique(stats::na.omit(da()$groupes)))))
  })
  output$plot_heatmap <- renderPlot({
    h <- donnees_heatmap(da(), rv$struct, input$filtre_groupe)
    g <- ggplot(h, aes(CE, Étudiant, fill = Niveau)) + geom_tile() +
      scale_fill_brewer(palette = "RdYlGn", na.value = "grey85") +
      labs(x = NULL, y = NULL) + theme_minimal(base_size = 12)
    if (nlevels(h$Étudiant) > 60) g <- g + theme(axis.text.y = element_blank())
    g
  })
  scores_affiches <- reactive({
    calculer_scores(da(), rv$struct, if (tri_ok()) rv$tri$theta else NULL, input$formats)
  })
  output$tab_scores <- DT::renderDT({
    DT::datatable(scores_affiches(), rownames = FALSE, selection = "none",
                  options = list(pageLength = 15, scrollX = TRUE, language = DT_FR))
  })
  observeEvent(input$valider_scores, {
    if (!prealable_ok(4)) return()
    if (!length(input$formats)) { showNotification("Choisissez au moins un format.", type = "warning"); return() }
    rv$formats_valides <- input$formats
    rv$scores_version <- rv$version
    journaliser("Scores validés", "", paste(names(FORMATS_SCORES)[FORMATS_SCORES %in% input$formats], collapse = " ; "))
  })
}
