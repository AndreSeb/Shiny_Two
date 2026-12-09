# =============================================================================
# Crée le gabarit vide et un jeu de données fictif pour tester l'application.
# À exécuter depuis le dossier Version_Two_alpha :
#   source("donnees/creer_exemples.R")
# =============================================================================

set.seed(2026)
dir.create("donnees", showWarnings = FALSE)

# ---- Structure de la grille fictive ------------------------------------------
grille <- data.frame(
  CE = paste0("CE", 1:9),
  Competence = c(rep("C1 - Analyser", 4), rep("C2 - Argumenter", 3), rep("C3 - Communiquer", 2)),
  Intitule = c("Identifie les éléments clés", "Établit des liens", "Mobilise les concepts",
               "Interprète les résultats", "Formule une thèse", "Appuie par des preuves",
               "Réfute les objections", "Structure le propos", "Respecte la langue"))
niveaux <- data.frame(Code = c("1", "2", "3", "4"), Valeur = 0:3,
                      Intitule = c("Insuffisant", "Passable", "Bien", "Excellent"))
descripteurs <- expand.grid(Niveau = niveaux$Code, CE = grille$CE, stringsAsFactors = FALSE)[, 2:1]
descripteurs$Descripteur <- paste0(grille$Intitule[match(descripteurs$CE, grille$CE)], " — ",
                                   tolower(niveaux$Intitule[match(descripteurs$Niveau, niveaux$Code)]))
# Deux niveaux presque identiques pour CE3 (pour illustrer l'assistant)
descripteurs$Descripteur[descripteurs$CE == "CE3" & descripteurs$Niveau == "2"] <- "Mobilise adéquatement les concepts"
descripteurs$Descripteur[descripteurs$CE == "CE3" & descripteurs$Niveau == "3"] <- "Mobilise bien les concepts"

# ---- Simulation GRM, une dimension par compétence ---------------------------
n <- 240
a <- matrix(0, 9, 3)
a[1:4, 1] <- c(1.8, 1.5, 0.5, 1.6)   # CE3 peu discriminant
a[5:7, 2] <- c(1.7, 1.4, 1.6)
a[8:9, 3] <- c(1.3, 1.5)
d <- rbind(c(2.5, 0.5, -1.5), c(2, 0, -2), c(1.2, 1.0, -1), c(4.5, 3.5, 2.2),  # CE4 trop facile
           c(2, 0.3, -1.8), c(2.2, 0, -2), c(1.8, -0.2, -2.2), c(2.4, 0.4, -1.4), c(2.1, 0.1, -1.9))
sigma <- matrix(c(1, .6, .5, .6, 1, .55, .5, .55, 1), 3)
groupe <- rep(c("A", "B"), each = n / 2)
obs <- mirt::simdata(a, d, n, itemtype = "graded", sigma = sigma)
# FDI sur CE6 : plus sévère dans le groupe B
dB <- d; dB[6, ] <- d[6, ] - 1.2
obsB <- mirt::simdata(a, dB, n / 2, itemtype = "graded", sigma = sigma)
obs[groupe == "B", ] <- obsB
obs <- obs + 1                       # codes 1 à 4
colnames(obs) <- grille$CE
obs <- as.data.frame(obs)

# Cas problèmes volontaires
obs[5, ]  <- 4                       # étudiant à 100 %
obs[17, ] <- 4
obs[30, ] <- 1                       # étudiant à 0 %
obs[c(40, 41), 2:8] <- NA            # taux de manquants élevé
obs[55, "CE5"] <- 7                  # code hors échelle
obs[sample(n, 6), "CE9"] <- NA
obs[, "CE10"] <- 4                   # critère à variance nulle (hors grille)
grille <- rbind(grille, data.frame(CE = "CE10", Competence = "C3 - Communiquer", Intitule = "Remet le travail"))
ids <- sprintf("E%03d", 1:n); ids[100] <- ids[99]   # identifiant en double

donnees <- data.frame(Identifiant = ids, Groupe = groupe, obs, check.names = FALSE)

openxlsx::write.xlsx(list(Observations = donnees, Grille = grille, Niveaux = niveaux,
                          Descripteurs = descripteurs),
                     "donnees/exemple_grille.xlsx", overwrite = TRUE)

# ---- Gabarit vide -------------------------------------------------------------
openxlsx::write.xlsx(list(
  Observations = data.frame(Identifiant = character(), Groupe = character(), CE1 = integer(), CE2 = integer(), CE3 = integer()),
  Grille = data.frame(CE = c("CE1", "CE2", "CE3"), Competence = c("C1", "C1", "C2"), Intitule = c("…", "…", "…")),
  Niveaux = data.frame(Code = c("1", "2", "3", "4"), Valeur = 0:3, Intitule = c("Insuffisant", "Passable", "Bien", "Excellent")),
  Descripteurs = data.frame(CE = "CE1", Niveau = "1", Descripteur = "…"),
  Lisez_moi = data.frame(Consigne = c(
    "Observations : une ligne par étudiant ; colonnes Identifiant, Groupe (facultatif), puis un CE par colonne.",
    "Grille : rattachement de chaque CE à une compétence et intitulé du CE.",
    "Niveaux : codes utilisés dans Observations, leur ordre (Valeur : 0 = niveau le plus bas) et leur intitulé.",
    "Descripteurs (facultatif) : texte de chaque niveau pour chaque CE (utilisé dans les rapports étudiants).",
    "Les feuilles Grille, Niveaux et Descripteurs sont facultatives, mais recommandées."))),
  "donnees/gabarit_grille.xlsx", overwrite = TRUE)

message("Fichiers créés : donnees/exemple_grille.xlsx et donnees/gabarit_grille.xlsx")
