# =============================================================================
# Étape 5 — Rapports et exportations
# =============================================================================

#' Trouve pandoc (RStudio, Positron, Quarto) si rmarkdown ne le voit pas.
configurer_pandoc <- function() {
  if (rmarkdown::pandoc_available()) return(TRUE)
  candidats <- c(
    file.path(Sys.getenv("LOCALAPPDATA"), "Programs/Positron/resources/app/quarto/bin/tools"),
    "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools",
    "C:/Program Files/Posit/RStudio/resources/app/bin/quarto/bin/tools",
    "C:/Program Files/Quarto/bin/tools",
    "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools",
    "/usr/lib/rstudio-server/bin/quarto/bin/tools")
  for (d in candidats) if (file.exists(file.path(d, c("pandoc.exe", "pandoc"))[1]) ||
                           file.exists(file.path(d, "pandoc"))) {
    Sys.setenv(RSTUDIO_PANDOC = d)
    if (rmarkdown::pandoc_available()) return(TRUE)
  }
  FALSE
}

# ---- PDF par impression d'un HTML (Chrome / Edge en mode headless) -----------------
# Évite LaTeX : plus rapide et indépendant de l'installation TeX.

trouver_navigateur <- function() {
  cands <- c(Sys.getenv("CHROME_PATH"),
             "C:/Program Files/Google/Chrome/Application/chrome.exe",
             "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
             "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
             "C:/Program Files/Microsoft/Edge/Application/msedge.exe",
             "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
             "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge",
             Sys.which(c("google-chrome", "chromium", "chromium-browser", "microsoft-edge")))
  cands <- cands[nzchar(cands) & file.exists(cands)]
  if (length(cands)) cands[1] else NULL
}

html_vers_pdf <- function(html, pdf) {
  nav <- trouver_navigateur()
  if (is.null(nav)) stop("Aucun navigateur Chrome ou Edge trouvé pour produire le PDF. Utilisez le format HTML ou définissez CHROME_PATH.")
  profil <- tempfile("profil_nav_")
  url <- paste0("file:///", gsub("\\\\", "/", normalizePath(html)))
  system2(nav, c("--headless=new", "--disable-gpu", "--no-pdf-header-footer", "--no-first-run",
                 paste0("--user-data-dir=", shQuote(profil)),
                 paste0("--print-to-pdf=", shQuote(normalizePath(pdf, mustWork = FALSE))), shQuote(url)),
          stdout = FALSE, stderr = FALSE, timeout = 120)
  unlink(profil, recursive = TRUE)
  if (!file.exists(pdf) || file.size(pdf) == 0) stop("La conversion en PDF a échoué.")
  invisible(pdf)
}

# ---- Exportation des tableaux ----------------------------------------------------

feuilles_resultats <- function(R) {
  f <- list(`Données préparées` = R$donnees_preparees,
            `Structure` = R$structure,
            `Décisions` = R$journal,
            `TCT` = R$tct$tableau,
            `Alpha` = R$tct$alpha)
  if (!is.null(R$cor_ce)) f$`Corrélations CE` <- do.call(rbind, lapply(names(R$cor_ce), function(cp) {
    r <- R$cor_ce[[cp]]$r
    if (is.null(r)) return(NULL)
    idx <- which(lower.tri(r), arr.ind = TRUE)
    data.frame(Compétence = cp, `CE A` = rownames(r)[idx[, 2]], `CE B` = rownames(r)[idx[, 1]],
               r = round(r[idx], 3), check.names = FALSE, row.names = NULL)
  }))
  if (!is.null(R$cor_comp)) f$`Corrélations compétences` <- R$cor_comp$tableau
  if (!is.null(R$tri)) {
    f$`Paramètres TRI` <- tableau_parametres(R$tri$par)
    if (!is.null(R$tri$fit$tableau)) f$`Ajustement items` <- R$tri$fit$tableau
    f$`Drapeaux TRI` <- R$tri$drapeaux
  }
  f$`Scores étudiants` <- R$scores
  if (!is.null(R$fdi$tableau)) f$`FDI par groupe` <- R$fdi$tableau
  if (!is.null(R$regles) && nrow(R$regles)) f$`Assistant (règles)` <- R$regles
  if (!is.null(R$llm) && nrow(R$llm)) f$`Assistant IA` <- cbind(Origine = "Générée par IA", R$llm)
  lapply(f, function(x) if (is.null(x)) data.frame(Note = "Non disponible") else as.data.frame(x, check.names = FALSE))
}

exporter_xlsx <- function(R, fichier) openxlsx::write.xlsx(feuilles_resultats(R), fichier, overwrite = TRUE)

exporter_ods <- function(R, fichier) {
  f <- feuilles_resultats(R)
  for (i in seq_along(f)) readODS::write_ods(f[[i]], fichier, sheet = names(f)[i], append = i > 1)
}

# ---- Rapport pour la personne enseignante ------------------------------------------

generer_rapport_enseignant <- function(R, elements, format = c("pdf", "html"), fichier) {
  format <- match.arg(format)
  tmp <- tempfile("rapport_"); dir.create(tmp)
  file.copy(c("rapports/rapport_enseignant.Rmd", "rapports/impression.css"), tmp)
  sortie <- rmarkdown::html_document(toc = TRUE, number_sections = TRUE, self_contained = TRUE,
                                     css = "impression.css", dev = "png")
  out <- rmarkdown::render(file.path(tmp, "rapport_enseignant.Rmd"), output_format = sortie,
                           params = list(R = R, elements = elements, format = format),
                           envir = new.env(), quiet = TRUE)
  if (format == "pdf") html_vers_pdf(out, fichier) else file.copy(out, fichier, overwrite = TRUE)
}

# ---- Rapports pour chaque personne étudiante ----------------------------------------

#' Contenu d'un rapport individuel (données de l'étudiant seulement + statistiques
#' agrégées du groupe si demandé).
contenu_etudiant <- function(i, R, options) {
  da <- R$da; st <- R$struct
  x <- da$mat[i, ]
  niv <- st$niveaux
  desc <- function(c, v) {
    if (is.na(v)) return("—")
    code <- niv$code[v + 1]
    if (!is.null(st$descripteurs)) {
      d <- st$descripteurs$descripteur[st$descripteurs$ce == c & st$descripteurs$code == code]
      if (length(d)) return(d[1])
    }
    niv$intitule[v + 1]
  }
  ce <- data.frame(
    Compétence = unname(st$competences[colnames(da$mat)]),
    Critère = paste0(colnames(da$mat), " — ", unname(st$intitules[colnames(da$mat)])),
    `Niveau obtenu` = ifelse(is.na(x), "Non évalué", paste0(niv$code[x + 1], " (", niv$intitule[x + 1], ")")),
    Descripteur = vapply(seq_along(x), function(j) desc(colnames(da$mat)[j], x[j]), ""),
    check.names = FALSE, row.names = NULL)

  comps <- unique(st$competences[colnames(da$mat)])
  K1 <- st$K - 1
  tc <- data.frame(Compétence = comps, check.names = FALSE)
  if ("brut" %in% options$formats || "pct" %in% options$formats) {
    s <- sapply(comps, function(cp) { cols <- colnames(da$mat)[st$competences[colnames(da$mat)] == cp]; sum(x[cols], na.rm = TRUE) })
    mx <- sapply(comps, function(cp) { cols <- colnames(da$mat)[st$competences[colnames(da$mat)] == cp]; sum(!is.na(x[cols])) * K1 })
    if ("brut" %in% options$formats) tc$Score <- paste0(s, " / ", mx)
    if ("pct" %in% options$formats) tc$`Pourcentage` <- sprintf("%.0f %%", 100 * s / mx)
    if (isTRUE(options$position)) {
      g <- if (!is.null(da$groupes)) da$groupes == da$groupes[i] else rep(TRUE, nrow(da$mat))
      tc$`Médiane du groupe (%)` <- sapply(comps, function(cp) {
        cols <- colnames(da$mat)[st$competences[colnames(da$mat)] == cp]
        sprintf("%.0f %%", stats::median(100 * rowSums(da$mat[g, cols, drop = FALSE], na.rm = TRUE) /
                                           (rowSums(!is.na(da$mat[g, cols, drop = FALSE])) * K1), na.rm = TRUE))
      })
    }
  }
  if ("theta" %in% options$formats && !is.null(R$tri$theta)) {
    th <- R$tri$theta
    tc$`Score TRI sur 100` <- sapply(comps, function(cp) if (cp %in% colnames(th$theta))
      sprintf("%.0f", theta_sur_100(th$theta[i, cp])) else "—")
  }
  if (isTRUE(options$exclu)) tc$Note <- "Résultat non calculé : étudiant exclu de l'analyse."
  list(id = da$ids[i], groupe = if (!is.null(da$groupes)) da$groupes[i] else NULL,
       titre = options$titre, ce = ce, competences = tc)
}

tableau_html <- function(df) {
  htmltools::tags$table(class = "table table-sm table-striped",
    htmltools::tags$thead(htmltools::tags$tr(lapply(names(df), htmltools::tags$th))),
    htmltools::tags$tbody(lapply(seq_len(nrow(df)), function(i)
      htmltools::tags$tr(lapply(df[i, ], function(v) htmltools::tags$td(as.character(v)))))))
}

html_etudiant <- function(cont) {
  htmltools::tagList(
    htmltools::tags$h3(cont$titre),
    htmltools::tags$p(htmltools::tags$b("Étudiant : "), cont$id,
                      if (!is.null(cont$groupe)) htmltools::tagList(" — ", htmltools::tags$b("Groupe : "), cont$groupe)),
    htmltools::tags$h4("Résultats par compétence"), tableau_html(cont$competences),
    htmltools::tags$h4("Résultats par critère"), tableau_html(cont$ce))
}

page_html_etudiant <- function(cont) {
  htmltools::tags$html(htmltools::tags$head(htmltools::tags$meta(charset = "utf-8"),
    htmltools::tags$title(paste("Rapport —", cont$id)),
    htmltools::tags$style("body{font-family:Arial,sans-serif;max-width:900px;margin:2em auto;}
      table{border-collapse:collapse;width:100%;margin-bottom:1.5em;} th,td{border:1px solid #ccc;padding:6px;text-align:left;vertical-align:top;}
      th{background:#eef2f7;} @page{size:A4;margin:1.5cm;} @media print{body{margin:0;max-width:none;}}")),
    htmltools::tags$body(html_etudiant(cont)))
}

nom_fichier_sur <- function(x) gsub("[^A-Za-z0-9_-]", "_", x)

generer_rapports_etudiants <- function(R, indices, options, format = c("html", "pdf"), fichier_zip, progression = NULL) {
  format <- match.arg(format)
  tmp <- tempfile("etudiants_"); dir.create(tmp)
  noms <- character()
  for (k in seq_along(indices)) {
    i <- indices[k]
    cont <- contenu_etudiant(i, R, options)
    base <- paste0("rapport_", nom_fichier_sur(cont$id))
    if (base %in% sub("\\.(html|pdf)$", "", noms)) base <- paste0(base, "_ligne", R$da$lignes[i])
    f <- file.path(tmp, paste0(base, ".html"))
    htmltools::save_html(page_html_etudiant(cont), f)
    if (format == "pdf") {
      p <- file.path(tmp, paste0(base, ".pdf"))
      html_vers_pdf(f, p); unlink(f); f <- p
    }
    noms <- c(noms, basename(f))
    if (!is.null(progression)) progression(k, length(indices))
  }
  zip::zip(fichier_zip, files = noms, root = tmp)
}
