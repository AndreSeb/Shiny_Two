# =============================================================================
# Serveur — Étape 0 : dépôt, structure, cas problèmes, exclusions confirmées
# (exécuté dans l'environnement de la session : voir app.R)
# =============================================================================

serveur_etape0 <- function() {

  output$dl_gabarit <- downloadHandler(
    filename = "gabarit_grille.xlsx",
    content = function(f) file.copy("donnees/gabarit_grille.xlsx", f))

  charger <- function(garder_exclusions = FALSE) {
    req(rv$fichier)
    res <- tryCatch({
      brut <- lire_fichier(rv$fichier$datapath, rv$fichier$name)
      st <- detecter_structure(brut, lettre_A_haut = !isFALSE(input$lettre_A_haut))
      list(brut = brut, st = st, rec = recoder(brut$obs, st))
    }, error = function(e) conditionMessage(e))
    if (is.character(res)) {
      rv$erreur <- res; rv$rec <- NULL; rv$struct <- NULL
      return(invisible(FALSE))
    }
    rv$erreur <- NULL; rv$brut <- res$brut; rv$struct <- res$st; rv$rec <- res$rec
    if (!garder_exclusions) {
      if (length(rv$exclus_lignes) || length(rv$exclus_ce))
        journaliser("Exclusions réinitialisées", "", "Nouveau fichier déposé : toutes les données sont de nouveau conservées.")
      rv$exclus_lignes <- integer(); rv$exclus_ce <- character()
      rv$exclus_info <- NULL
    }
    modifier_donnees()
    invisible(TRUE)
  }

  observeEvent(input$fichier, {
    rv$fichier <- input$fichier
    if (charger()) journaliser("Dépôt des données", input$fichier$name,
                               sprintf("%d lignes, %d critères", nrow(rv$rec$mat), length(rv$struct$ce)))
  })

  output$erreur_lecture <- renderUI({
    if (!is.null(rv$erreur)) div(class = "alert alert-danger", icon("triangle-exclamation"), " ", rv$erreur)
    else if (is.null(rv$rec)) p(class = "text-muted", "Déposez un fichier pour afficher sa structure.")
  })

  output$ui_lettres <- renderUI({
    req(rv$struct)
    if (rv$struct$codage == "alphabétique" && is.null(rv$brut$niveaux))
      checkboxInput("lettre_A_haut", "La lettre A désigne le niveau le plus élevé", TRUE)
  })
  observeEvent(input$lettre_A_haut, {
    if (charger(garder_exclusions = TRUE))
      journaliser("Ordre des lettres", "", if (input$lettre_A_haut) "A = niveau le plus élevé" else "A = niveau le plus bas")
  }, ignoreInit = TRUE)

  observeEvent(input$strategie_na, {
    req(rv$rec)
    modifier_donnees()
    journaliser("Stratégie des données manquantes", "",
                if (input$strategie_na == "conserver") "Conserver en NA" else "Imputer par la médiane du critère")
  }, ignoreInit = TRUE)

  # ---- Rapport de structure ---------------------------------------------------
  output$tab_structure <- renderTable({ req(rv$rec); rapport_structure(rv$struct, rv$rec) })

  output$tab_grille <- DT::renderDT({
    req(rv$struct)
    DT::datatable(tableau_grille(rv$struct), rownames = FALSE, selection = "none",
                  editable = list(target = "cell", disable = list(columns = c(0, 1))),
                  options = list(dom = "tp", pageLength = 8, language = DT_FR))
  })
  observeEvent(input$tab_grille_cell_edit, {
    e <- input$tab_grille_cell_edit
    ce <- rv$struct$ce[e$row]
    ancien <- rv$struct$competences[ce]
    if (identical(trimws(e$value), "") || identical(e$value, ancien)) return()
    rv$struct$competences[ce] <- trimws(e$value)
    modifier_donnees()
    journaliser("Rattachement modifié", ce, sprintf("%s → %s", ancien, e$value))
  })

  output$tab_distribution <- DT::renderDT({
    req(rv$rec)
    DT::datatable(distribution_niveaux(rv$rec$mat[lignes_actives(), ce_actifs(), drop = FALSE], rv$struct),
                  rownames = FALSE, selection = "none",
                  options = list(dom = "t", pageLength = 100, language = DT_FR))
  })

  # ---- Cas problèmes ----------------------------------------------------------
  output$tab_cas <- DT::renderDT({
    req(rv$rec)
    x <- cas()
    DT::datatable(data.frame(Cible = x$cible, Objet = x$etiquette, Problème = x$probleme, Valeur = x$valeur,
                             check.names = FALSE),
                  rownames = FALSE, selection = "multiple",
                  options = list(pageLength = 10, language = DT_FR))
  })

  observeEvent(input$exclure, {
    sel <- input$tab_cas_rows_selected
    if (!length(sel)) { showNotification("Sélectionnez d'abord au moins un cas.", type = "warning"); return() }
    x <- cas()[sel, ]
    ignores <- x[x$cible == "Étudiant et critère", ]
    x <- x[x$cible != "Étudiant et critère", ]
    if (!nrow(x)) {
      showNotification("Les valeurs hors de l'échelle se corrigent dans le fichier source (puis nouveau dépôt).", type = "warning")
      return()
    }
    # Un objet peut avoir plusieurs problèmes : on regroupe les motifs
    obj <- unique(x[, c("cible", "objet", "etiquette")])
    obj$motif <- vapply(seq_len(nrow(obj)), function(i)
      paste(x$probleme[x$cible == obj$cible[i] & x$objet == obj$objet[i]], collapse = " ; "), "")
    rv$en_attente <- obj
    showModal(modalDialog(
      title = "Confirmer l'exclusion",
      p(strong("Vous allez exclure de l'analyse :")),
      tags$ul(lapply(seq_len(nrow(obj)), function(i)
        tags$li(strong(paste0(obj$cible[i], " — ", obj$etiquette[i])), " : ", obj$motif[i]))),
      if (nrow(ignores)) p(class = "text-muted", sprintf("%d valeur(s) hors de l'échelle ignorée(s) : elles se corrigent dans le fichier source.", nrow(ignores))),
      p("Cette décision sera consignée dans le rapport. Vous pourrez la réintégrer à tout moment."),
      footer = tagList(modalButton("Annuler"),
                       actionButton("confirmer_exclusion", "Confirmer l'exclusion", class = "btn-danger"))))
  })

  observeEvent(input$confirmer_exclusion, {
    obj <- rv$en_attente; req(obj)
    avant <- paste(cas()$objet, cas()$probleme)
    et <- obj[obj$cible == "Étudiant", ]; cr <- obj[obj$cible == "Critère", ]
    rv$exclus_lignes <- union(rv$exclus_lignes, as.integer(et$objet))
    rv$exclus_ce <- union(rv$exclus_ce, cr$objet)
    rv$exclus_info <- rbind(rv$exclus_info, data.frame(Type = obj$cible, Clé = obj$objet, Objet = obj$etiquette,
                                                       Motif = obj$motif, check.names = FALSE))
    for (i in seq_len(nrow(obj))) journaliser("Exclusion confirmée", obj$etiquette[i], obj$motif[i])
    modifier_donnees()
    rv$en_attente <- NULL
    removeModal()
    apres <- paste(cas()$objet, cas()$probleme)
    nouveaux <- setdiff(apres, avant)
    showNotification(if (length(nouveaux))
      sprintf("Vérifications relancées : %d nouveau(x) cas signalé(s). Ils ne sont pas retirés : à vous de décider.", length(nouveaux))
      else "Vérifications relancées : aucun nouveau cas.", type = if (length(nouveaux)) "warning" else "message", duration = 8)
  })

  output$tab_exclus <- DT::renderDT({
    x <- rv$exclus_info
    if (is.null(x)) x <- data.frame(Type = character(), Objet = character(), Motif = character())
    DT::datatable(x[, c("Type", "Objet", "Motif")], rownames = FALSE, selection = "multiple",
                  options = list(dom = "tp", pageLength = 8, language = DT_FR))
  })

  observeEvent(input$reintegrer, {
    sel <- input$tab_exclus_rows_selected
    if (!length(sel)) { showNotification("Sélectionnez d'abord au moins une exclusion.", type = "warning"); return() }
    x <- rv$exclus_info[sel, ]
    rv$exclus_lignes <- setdiff(rv$exclus_lignes, as.integer(x$Clé[x$Type == "Étudiant"]))
    rv$exclus_ce <- setdiff(rv$exclus_ce, x$Clé[x$Type == "Critère"])
    rv$exclus_info <- rv$exclus_info[-sel, , drop = FALSE]
    if (!nrow(rv$exclus_info)) rv$exclus_info <- NULL
    for (i in seq_len(nrow(x))) journaliser("Réintégration", x$Objet[i])
    modifier_donnees()
  })

  # ---- Validation et mode rapide ------------------------------------------------
  output$ui_validation0 <- renderUI({
    req(rv$rec)
    pre <- prealables_tri(da()$mat)
    n_cas <- nrow(cas())
    tagList(
      p(sprintf("%d étudiant(s) et %d critère(s) actifs ; %d cas problème(s) conservé(s).",
                length(lignes_actives()), length(ce_actifs()), n_cas)),
      if (length(pre)) div(class = "alert alert-warning small",
                           strong("La TRI ne pourra pas être estimée tant que :"),
                           tags$ul(lapply(pre, tags$li)),
                           "Vous pouvez exclure ces cas (avec confirmation) ou valider quand même pour la TCT."),
      if (rv$valide0 == rv$version)
        tagList(div(class = "text-success mb-2", icon("circle-check"), " Données validées."),
                actionButton("mode_rapide", "Mode rapide (étapes 1 à 4 avec les réglages par défaut)",
                             icon = icon("forward-fast"), class = "btn-outline-primary btn-sm"))
      else actionButton("valider0", "Valider les données", icon = icon("check"), class = "btn-success"))
  })

  observeEvent(input$valider0, {
    rv$valide0 <- rv$version
    journaliser("Données validées", "", sprintf("%d étudiants, %d critères actifs ; %d cas problèmes conservés",
                                                length(lignes_actives()), length(ce_actifs()), nrow(cas())))
  })

  observeEvent(input$mode_rapide, {
    pre <- prealables_tri(da()$mat)
    if (length(pre)) {
      showModal(modalDialog(title = "Mode rapide impossible",
                            p("La TRI ne peut pas être estimée :"), tags$ul(lapply(pre, tags$li)),
                            p("Rien n'a été retiré. Décidez à l'étape 0 s'il faut exclure ces cas.")))
      return()
    }
    journaliser("Mode rapide lancé")
    lancer_tct()
    if (!lancer_tri()) return()
    if (a_groupes()) lancer_fdi()
    rv$vu3 <- rv$version
    updateCheckboxGroupInput(session, "formats", selected = c("brut", "pct", "comp", "theta"))
    rv$formats_valides <- c("brut", "pct", "comp", "theta")
    rv$scores_version <- rv$version
    rv$etape <- "5"
  })

  output$dl_donnees_prep <- downloadHandler(
    filename = function() "donnees_preparees.xlsx",
    content = function(f) openxlsx::write.xlsx(list(`Données préparées` = donnees_preparees_df(), Décisions = rv$journal), f))

  env_session <- parent.env(environment())
  env_session$donnees_preparees_df <- function() {
    d <- da()
    out <- data.frame(Identifiant = d$ids, check.names = FALSE)
    if (!is.null(d$groupes)) out$Groupe <- d$groupes
    cbind(out, as.data.frame(d$mat))
  }
}

# Traduction française des tableaux DT (sans appel réseau)
DT_FR <- list(search = "Rechercher :", lengthMenu = "Afficher _MENU_ lignes",
              info = "Lignes _START_ à _END_ sur _TOTAL_", infoEmpty = "Aucune ligne",
              infoFiltered = "(filtré de _MAX_ lignes)", zeroRecords = "Aucun élément correspondant",
              emptyTable = "Aucun élément", paginate = list(first = "Premier", last = "Dernier",
                                                            `next` = "Suivant", previous = "Précédent"))
