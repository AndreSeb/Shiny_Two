# =============================================================================
# Serveur — Assistant d'interprétation, niveau 2 (LLM, optionnel)
# (exécuté dans l'environnement de la session : voir app.R)
# =============================================================================

serveur_llm <- function() {
  budget_tick <- reactiveVal(0)

  # ---- Activation (explicite, à chaque session) -----------------------------
  observeEvent(input$llm_switch, {
    if (!isTRUE(input$llm_switch)) {
      if (rv$llm_actif) journaliser("Assistant IA désactivé")
      rv$llm_actif <- FALSE; return()
    }
    d <- llm_disponible()
    if (!d$ok) {
      showModal(modalDialog(title = "Assistant IA indisponible", p(d$raison),
                            p("L'application continue de fonctionner avec l'assistant à règles (niveau 1).")))
      update_switch("llm_switch", value = FALSE); return()
    }
    b <- etat_budget()
    showModal(modalDialog(title = "Activer l'assistant IA (niveau 2) ?",
      p("L'assistant IA analyse le texte de votre grille et propose des pistes de révision. Il utilise le modèle ",
        strong(CONFIG$llm$modele), " (", CONFIG$llm$fournisseur, ")."),
      p(strong("Informations transmises : "), "uniquement les statistiques agrégées par critère et les libellés de la grille ",
        "(compétences, critères, niveaux, descripteurs). ", strong("Aucune donnée individuelle d'étudiant"),
        " (identifiant, groupe, réponses) n'est transmise. La requête vous sera montrée avant chaque envoi."),
      p("L'IA suggère, vous décidez : elle ne peut ni exclure ni modifier quoi que ce soit."),
      p(sprintf("Budget mensuel de l'application : %.2f $ US dépensés sur %.2f $ US (%s).", b$depense, b$plafond, b$mois)),
      footer = tagList(actionButton("llm_refuser", "Annuler"),
                       actionButton("llm_accepter", "J'accepte", class = "btn-primary"))))
  }, ignoreInit = TRUE)
  observeEvent(input$llm_refuser, { removeModal(); update_switch("llm_switch", value = FALSE) })
  observeEvent(input$llm_accepter, { removeModal(); rv$llm_actif <- TRUE; journaliser("Assistant IA activé", "", CONFIG$llm$modele) })

  budget <- reactive({ budget_tick(); invalidateLater(60000); etat_budget() })

  output$badge_budget <- renderUI({
    req(rv$llm_actif)
    b <- budget()
    cl <- if (b$proportion >= 1) "text-danger" else if (b$proportion >= CONFIG$llm$seuil_alerte) "text-warning" else "text-muted"
    span(class = paste("budget", cl), icon("robot"), sprintf(" IA : %.2f $ / %.0f $ US ce mois", b$depense, b$plafond))
  })

  # ---- Demande d'avis ----------------------------------------------------------
  bloc_llm <- function(suffixe) renderUI({
    req(rv$llm_actif)
    b <- budget()
    card(card_header(tagList(span(class = "etiquette-ia", "IA"), " Avis de l'assistant IA (niveau 2)")),
      if (b$proportion >= 1)
        div(class = "alert alert-secondary", sprintf("Budget mensuel atteint : l'assistant IA est désactivé pour toute l'application jusqu'au %s. L'assistant à règles reste disponible.",
                                                     format(b$reactivation, "%d/%m/%Y")))
      else tagList(
        if (b$proportion >= CONFIG$llm$seuil_alerte)
          div(class = "alert alert-warning small", sprintf("Attention : %.0f %% du budget mensuel est utilisé.", 100 * b$proportion)),
        actionButton(paste0("llm_demander_", suffixe), "Demander l'avis de l'IA", icon = icon("wand-magic-sparkles"),
                     class = "btn-outline-primary mb-2")),
      if (!is.null(rv$llm) && nrow(rv$llm))
        tagList(p(span(class = "etiquette-ia", "Générée par IA"),
                  " Ces suggestions s'appuient sur les indicateurs cités ; examinez-les avant toute décision."),
                DT::renderDT(DT::datatable(rv$llm, rownames = FALSE, selection = "none",
                                           options = list(dom = "tp", pageLength = 10, language = DT_FR)))))
  })
  output$ui_llm_3 <- bloc_llm("3")
  output$ui_llm_5 <- bloc_llm("5")

  demander <- function() {
    req(tri_ok())
    rq <- construire_requete(rv$struct, ce_actifs(), if (tct_ok()) tct() else NULL, tri_complet(),
                             if (fdi_ok()) fdi() else NULL, regles())
    rv$llm_requete <- rq
    showModal(modalDialog(title = "Requête qui sera envoyée", size = "l",
      p("Vérifiez le contenu : seules des statistiques agrégées et les libellés de la grille sont transmis."),
      tags$pre(class = "requete", rq),
      p(sprintf("Coût estimé (maximum) : %.4f $ US — budget restant ce mois : %.4f $ US.", estimer_cout(rq), budget()$restant)),
      footer = tagList(modalButton("Annuler"), actionButton("llm_envoyer", "Envoyer", class = "btn-primary"))))
  }
  observeEvent(input$llm_demander_3, demander())
  observeEvent(input$llm_demander_5, demander())

  observeEvent(input$llm_envoyer, {
    removeModal()
    res <- withProgress(message = "Analyse par l'IA…", value = 0.5, appeler_llm(rv$llm_requete))
    budget_tick(budget_tick() + 1)
    if (!is.null(res$erreur)) {
      showNotification(paste(res$erreur, "— L'assistant à règles reste disponible."), type = "error", duration = 12)
      return()
    }
    names(res$suggestions) <- c("CE", "Problème", "Explication", "Suggestion", "Indicateurs")[seq_along(res$suggestions)]
    rv$llm <- res$suggestions
    journaliser("Avis IA obtenu", "", sprintf("%d suggestion(s), coût %.4f $ US", nrow(res$suggestions), res$cout))
  })
}
