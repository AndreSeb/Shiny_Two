# =============================================================================
# Version_Two_alpha — Analyse d'une grille d'évaluation descriptive
# Les fichiers du dossier R/ sont chargés automatiquement par Shiny.
# =============================================================================

library(shiny)
library(bslib)
library(ggplot2)

options(shiny.maxRequestSize = 30 * 1024^2)
configurer_pandoc()

ETAPES <- as.character(0:5)
LIB_ETATS <- c(fait = "✅ Terminée", en_cours = "▶ En cours", a_faire = "À faire",
               a_recalculer = "⟳ À recalculer", verrouille = "🔒 Verrouillée")

ui <- page_navbar(
  title = "Analyse de grille — Version_Two_alpha",
  theme = bs_theme(version = 5, preset = "flatly"),
  header = tags$head(tags$link(rel = "stylesheet", href = "style.css")),
  nav_panel("Analyse",
    uiOutput("barre_progression"),
    navset_hidden(id = "etapes",
      nav_panel_hidden("0", ui_etape0()),
      nav_panel_hidden("1", ui_etape1()),
      nav_panel_hidden("2", ui_etape2()),
      nav_panel_hidden("3", ui_etape3()),
      nav_panel_hidden("4", ui_etape4()),
      nav_panel_hidden("5", ui_etape5())),
    uiOutput("nav_bas")),
  nav_spacer(),
  nav_item(uiOutput("badge_budget")),
  nav_item(input_switch("llm_switch", "Assistant IA (niveau 2)", FALSE)),
  nav_item(actionButton("ouvrir_reglages", "Réglages", icon = icon("gear"), class = "btn-sm btn-light"))
)

server <- function(input, output, session) {

  # ===========================================================================
  # État partagé
  # ===========================================================================
  rv <- reactiveValues(
    etape = "0", fichier = NULL, brut = NULL, struct = NULL, rec = NULL, erreur = NULL,
    exclus_lignes = integer(), exclus_ce = character(), version = 0L, valide0 = -1L,
    tct_version = -1L, tri = NULL, tri_version = -1L, fdi = NULL, fdi_version = -1L,
    vu3 = -1L, scores_version = -1L, formats_valides = NULL,
    journal = data.frame(Horodatage = character(), Action = character(), Cible = character(), Détail = character(),
                         check.names = FALSE),
    seuils = SEUILS_DEFAUT, llm_actif = FALSE, llm = NULL, llm_requete = NULL)

  journaliser <- function(action, cible = "", detail = "") {
    rv$journal <- rbind(rv$journal, data.frame(Horodatage = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                                               Action = action, Cible = cible, Détail = detail, check.names = FALSE))
  }
  modifier_donnees <- function() rv$version <- rv$version + 1L

  lignes_actives <- reactive({ req(rv$rec); setdiff(seq_len(nrow(rv$rec$mat)), rv$exclus_lignes) })
  ce_actifs <- reactive({ req(rv$struct); setdiff(rv$struct$ce, rv$exclus_ce) })
  da <- reactive({ req(rv$rec); donnees_actives(rv$rec, lignes_actives(), ce_actifs(), input$strategie_na) })
  a_groupes <- reactive(!is.null(rv$rec$groupes) && length(unique(stats::na.omit(da()$groupes))) > 1)

  cas <- reactive({
    req(rv$rec)
    cas_problemes(rv$rec$mat, rv$rec$ids, rv$rec$groupes, rv$struct, rv$rec$invalides, rv$seuils,
                  lignes_actives(), ce_actifs())
  })

  # Résultats « à jour » (calculés sur la version courante des données)
  tct_ok <- reactive(rv$tct_version == rv$version)
  tri_ok <- reactive(!is.null(rv$tri) && rv$tri_version == rv$version)
  fdi_ok <- reactive(!is.null(rv$fdi) && rv$fdi_version == rv$version)

  # tct() est défini dans serveur_etapes1a4() (données figées au lancement)
  tri_complet <- reactive({
    req(rv$tri)
    t <- rv$tri
    t$drapeaux <- drapeaux_items_tri(t$par, t$fit$tableau, t$ajust$categories, t$mat, rv$struct$niveaux, rv$seuils)
    t$drapeaux_modele <- drapeaux_modele(t$ajust, rv$struct$competences, t$cors, t$theta$fiabilite, nrow(t$mat), rv$seuils)
    t
  })
  fdi <- reactive({
    req(rv$fdi)
    f <- rv$fdi
    if (!is.null(f$tableau))
      f$tableau$FDI <- ifelse(!is.na(f$tableau$p_ajuste) & f$tableau$p_ajuste < 0.05,
                              ifelse(!is.na(f$tableau$Effet) & f$tableau$Effet >= rv$seuils$dif_effet_min,
                                     "FDI important", "FDI significatif mais faible"), "Pas de FDI détecté")
    f
  })

  regles <- reactive({
    req(rv$struct)
    res <- list(cas = tryCatch(cas(), error = function(e) NULL))
    if (tct_ok()) res$tct <- tct()
    if (tri_ok()) res$tri <- tri_complet()
    if (fdi_ok()) res$fdi <- fdi()
    assistant_regles(res, rv$struct, rv$seuils)
  })

  # ===========================================================================
  # États des étapes et navigation
  # ===========================================================================
  etats <- reactive({
    e <- setNames(rep("verrouille", 6), ETAPES)
    drap <- setNames(rep(FALSE, 6), ETAPES)
    if (is.null(rv$rec)) { e["0"] <- "en_cours"; return(list(etat = e, drap = drap)) }
    e["0"] <- if (rv$valide0 == rv$version) "fait" else "en_cours"
    drap["0"] <- nrow(cas()) > 0
    # Une étape déjà calculée sur d'anciennes données est « à recalculer » (jamais recalculée en silence)
    a_eu <- c("1" = rv$tct_version >= 0, "2" = !is.null(rv$tri), "3" = rv$vu3 >= 0,
              "4" = rv$scores_version >= 0, "5" = FALSE)
    courant <- c("1" = tct_ok(), "2" = tri_ok(), "3" = rv$vu3 == rv$version,
                 "4" = rv$scores_version == rv$version, "5" = FALSE)
    bloque <- e["0"] != "fait"
    for (k in c("1", "2", "3", "4", "5")) {
      if (!bloque) {
        e[k] <- if (courant[k]) "fait" else if (a_eu[k]) "a_recalculer" else "a_faire"
        if (e[k] != "fait") bloque <- TRUE
      } else e[k] <- if (a_eu[k]) "a_recalculer" else "verrouille"
    }
    if (e["1"] == "fait") drap["1"] <- tct()$n_drapeaux > 0
    if (e["2"] == "fait") drap["2"] <- length(tri_complet()$drapeaux_modele) > 0
    if (tri_ok()) drap["3"] <- any(tri_complet()$drapeaux$Drapeaux != "") ||
      (fdi_ok() && !is.null(fdi()$tableau) && any(fdi()$tableau$FDI == "FDI important"))
    list(etat = e, drap = drap)
  })

  # L'étape précédente doit être terminée et à jour pour lancer une analyse
  prealable_ok <- function(k) {
    ok <- etats()$etat[as.character(k - 1)] == "fait"
    if (!ok) showNotification(sprintf("Terminez d'abord l'étape %d (données à jour et validées).", k - 1), type = "warning")
    ok
  }

  output$barre_progression <- renderUI({
    s <- etats()
    div(class = "stepper", lapply(ETAPES, function(k) {
      et <- s$etat[k]
      actionButton(paste0("aller_", k),
                   HTML(paste0(TITRES_ETAPES[k], if (s$drap[k]) " 🚩" else "",
                               "<span class='etat'>", LIB_ETATS[et], "</span>")),
                   class = paste0("step-", et, if (rv$etape == k) " step-actif" else ""),
                   disabled = if (et == "verrouille") "disabled" else NULL)
    }))
  })
  lapply(ETAPES, function(k) observeEvent(input[[paste0("aller_", k)]], {
    if (etats()$etat[k] != "verrouille") rv$etape <- k
  }))
  observeEvent(rv$etape, nav_select("etapes", rv$etape))

  output$nav_bas <- renderUI({
    k <- as.integer(rv$etape); s <- etats()$etat
    suivant_ok <- if (k == 3) tri_ok() else k < 5 && s[as.character(k)] == "fait"
    div(class = "nav-bas",
        if (k > 0) actionButton("precedent", "Précédent", icon = icon("arrow-left")) else span(),
        if (k < 5) actionButton("suivant", "Suivant", icon = icon("arrow-right"), class = "btn-primary",
                                disabled = if (!isTRUE(suivant_ok)) "disabled" else NULL) else span())
  })
  observeEvent(input$precedent, rv$etape <- as.character(as.integer(rv$etape) - 1))
  observeEvent(input$suivant, {
    k <- as.integer(rv$etape)
    if (k == 3) { rv$vu3 <- rv$version; journaliser("Étape 3 validée") }
    rv$etape <- as.character(k + 1)
  })

  # Interprétation (assistant à règles) dans chaque étape
  lapply(c("0", "1", "2", "3"), function(k) output[[paste0("interp_", k)]] <- renderUI({
    r <- tryCatch(regles(), error = function(e) NULL)
    if (is.null(r)) return(p(class = "text-muted", "Aucun résultat pour l'instant."))
    r <- r[r$Étape == k, ]
    if (!nrow(r)) return(p(class = "text-muted", "Aucun constat particulier pour cette étape."))
    tags$ul(lapply(seq_len(nrow(r)), function(i) tags$li(
      strong(r$Constat[i]), br(), r$Piste[i], br(),
      span(class = "small text-muted", paste0(r$Règle[i], " — valeurs : ", r$Valeurs[i])))))
  }))

  alerte_recalcul <- function(k) renderUI({
    if (etats()$etat[k] == "a_recalculer")
      div(class = "alerte-recalcul", icon("rotate"), " Les données ont changé depuis la dernière analyse. ",
          "Les résultats affichés ne sont plus à jour : relancez l'analyse. Rien n'a été recalculé automatiquement.")
  })
  output$alerte_1 <- alerte_recalcul("1")
  output$alerte_2 <- alerte_recalcul("2")
  output$alerte_4 <- alerte_recalcul("4")
  output$alerte_3b <- alerte_recalcul("3")

  # ===========================================================================
  # Réglages des seuils
  # ===========================================================================
  observeEvent(input$ouvrir_reglages, {
    showModal(modalDialog(title = "Réglages des seuils des drapeaux", size = "l", easyClose = TRUE,
      do.call(layout_columns, c(list(col_widths = c(6, 6)), lapply(names(SEUILS_DEFAUT), function(n)
          numericInput(paste0("seuil_", n), LIBELLES_SEUILS[n], rv$seuils[[n]], step = 0.01)))),
      footer = tagList(actionButton("seuils_defaut", "Rétablir les valeurs par défaut"),
                       modalButton("Annuler"), actionButton("seuils_appliquer", "Appliquer", class = "btn-primary"))))
  })
  observeEvent(input$seuils_appliquer, {
    for (n in names(SEUILS_DEFAUT)) if (!is.na(input[[paste0("seuil_", n)]])) rv$seuils[[n]] <- input[[paste0("seuil_", n)]]
    journaliser("Seuils modifiés"); removeModal()
  })
  observeEvent(input$seuils_defaut, {
    for (n in names(SEUILS_DEFAUT)) updateNumericInput(session, paste0("seuil_", n), value = SEUILS_DEFAUT[[n]])
  })

  # ===========================================================================
  # Étapes
  # ===========================================================================
  # Les fonctions serveur des étapes partagent l'environnement de cette session
  # (input, output, rv et les expressions réactives ci-dessus).
  for (f in list(serveur_etape0, serveur_etapes1a4, serveur_etape5, serveur_llm)) {
    environment(f) <- environment()
    f()
  }
}

shinyApp(ui, server)
