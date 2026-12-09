# Cahier des charges — Application Shiny d'analyse d'une grille d'évaluation descriptive

*Version de travail — 9 décembre 2026*

---

## 1. Objet

Développer une application **R Shiny** qui, à partir des résultats d'une tâche d'évaluation corrigée au moyen d'une **échelle descriptive (ED)**, permet :

1. de vérifier la structure du fichier et de préparer les données ;
2. d'évaluer la qualité de la tâche et de la grille selon la **théorie classique des tests (TCT)** ;
3. de l'évaluer selon la **théorie de la réponse aux items (TRI)** ;
4. de diagnostiquer chacun des items (critères d'évaluation) de la grille ;
5. de produire les scores des étudiants ;
6. d'exporter un rapport PDF et un fichier de résultats (ODS/XLSX).

L'application est organisée en **onglets séquentiels (étapes 0 à 5)**. L'utilisateur passe d'une étape à l'autre à l'aide d'un bouton « Passer à l'étape suivante ».

## 2. Utilisateurs et contexte

- **Utilisateurs visés** : enseignants, conseillers pédagogiques et chercheurs qui veulent analyser la qualité d'une grille d'évaluation critériée.
- **Niveau attendu** : aucune connaissance de R n'est nécessaire. L'application doit vulgariser les indicateurs (TCT, TRI) et signaler les problèmes par des drapeaux 🚩.
- **Unité d'analyse** : **une tâche = un fichier d'observations**.

## 3. Données d'entrée

| Élément | Exigence |
|---|---|
| Formats acceptés | `.xlsx`, `.xls`, `.ods`, `.csv` (détection automatique du séparateur et de l'encodage) |
| Lignes | Un étudiant par ligne |
| Colonnes | Identifiant de l'étudiant, groupe (optionnel), puis un critère d'évaluation (CE) par colonne |
| Métadonnées | Rattachement de chaque CE à une compétence, intitulés des critères et des niveaux (dans une feuille dédiée ou saisis dans l'application) |
| Codage des niveaux | Numérique (0–4, 1–5, …) ou alphabétique (A–E, « Excellent »…) ; à recoder en entiers ordonnés |

> **À fournir :** un fichier modèle (gabarit Excel/ODS) téléchargeable depuis l'application.

---

## 4. Exigences fonctionnelles

### Étape 0 — Premier passage : structure et préparation des données

**Entrée :** le fichier d'observations.

**Vérification de l'échelle.** L'application détecte ou demande à l'utilisateur :

- le nombre d'étudiants ;
- le nombre de compétences ;
- le nombre de critères d'évaluation (CE) ;
- le nombre de niveaux par CE ;
- le type de codage des niveaux (numérique, alphabétique, libellé) ;
- les intitulés des compétences, des critères et des niveaux ;
- le nombre de groupes.

**Préparation des données :**

- conversion des résultats en format analysable (niveaux recodés en entiers ordonnés à partir de 0) ;
- suppression ou signalement des cas à 0 % et à 100 % (étudiants ayant le niveau minimal ou maximal à tous les CE ; CE où tous les étudiants ont le même niveau) ;
- gestion des données manquantes : comptage par étudiant et par CE, puis choix de la stratégie (exclusion de l'étudiant, conservation en `NA` pour la TRI, imputation).

**Sorties :**

- un **rapport de structure de l'ED** (à l'écran et téléchargeable) ;
- un **diagnostic de qualité de l'échelle** : niveaux jamais utilisés, distribution des niveaux par CE, taux de données manquantes ;
- un **jeu de données prêt pour l'analyse**, exportable en Excel ou conservé en mémoire sous forme de `data.frame` (au choix de l'utilisateur).

**Critère d'acceptation :** un fichier conforme au gabarit est lu sans intervention. Un fichier non conforme produit un message d'erreur clair qui indique la ligne ou la colonne fautive.

### Étape 1 — Qualité de la tâche et de la grille : TCT

- Générer le **tableau TCT** par CE : moyenne, écart-type, indice de difficulté (moyenne / score maximal), corrélation item-total corrigée (discrimination), alpha de Cronbach si le CE est retiré.
- Calculer l'**alpha de Cronbach** (et, idéalement, l'oméga) global et par compétence.
- Générer un **bilan TCT** avec drapeaux 🚩 :
  - CE trop facile ou trop difficile (seuils paramétrables, par exemple difficulté > 0,90 ou < 0,20) ;
  - discrimination faible (par exemple r corrigé < 0,20) ;
  - CE dont le retrait augmente l'alpha.
- Affichage **à l'écran** et dans un **rapport TCT** téléchargeable.
- Bouton « Passer à l'étape suivante ».

**Objectif :** permettre d'identifier les faiblesses potentielles de la tâche et de la grille avant la modélisation TRI.

### Étape 2 — Qualité de la tâche et de la grille : TRI

- Modélisation polytomique avec **`mirt`** : modèle à réponse graduée (GRM) par défaut, crédit partiel généralisé (GPCM) en option.
- Estimation des paramètres d'items avec leurs **erreurs-types (SE)** et leurs **intervalles de confiance (IC)**.
- Indices d'ajustement des items : **Infit / Outfit** (avec seuils indicatifs, par exemple 0,7–1,3).
- Ajustement global du modèle : M2, RMSEA, CFI/TLI lorsque c'est calculable.
- Courbe d'information du test et fidélité marginale.
- Bouton « Passer à l'étape suivante ».

### Étape 3 — Qualité des items de la grille : TRI

- **Courbes caractéristiques (CCI)** CE par CE : sélection du CE dans une liste, avec courbes par catégorie et courbe d'information de l'item.
- **Analyse des items problématiques 🚩** : seuils désordonnés, discrimination faible, mauvais ajustement (Infit/Outfit), catégories peu utilisées.
- Synthèse des CE à réviser, avec une courte explication en langage clair.
- Bouton « Passer à l'étape suivante ».

### Étape 4 — Génération des scores des étudiants

- **Heatmap étudiants × CE** (niveaux obtenus), triable par score et filtrable par groupe.
- **Cases à cocher** pour choisir les formats de scores totaux :
  - score brut ;
  - pourcentage ;
  - score par compétence ;
  - score TRI (θ, estimation EAP) avec son erreur-type ;
  - score TRI remis à l'échelle (par exemple sur 100).
- Tableau des scores consultable à l'écran.
- Bouton « Passer à l'étape 5 ».

### Étape 5 — Exportation : rapport PDF et fichier ODS/XLSX

- **Sélection des éléments** à inclure dans le rapport PDF (cases à cocher) : structure de l'ED, bilan TCT, résultats TRI, CCI, items problématiques, heatmap, scores.
- **Génération du rapport PDF**, paramétré à partir des choix de l'utilisateur.
- **Génération d'un fichier ODS/XLSX** contenant au minimum les feuilles « Données préparées », « TCT », « Paramètres TRI » et « Scores étudiants ».

---

## 5. Exigences non fonctionnelles

- **Langue** : interface et rapports en français.
- **Navigation** : séquentielle. Une étape ne devient accessible que si la précédente est validée.
- **Paramétrage** : les seuils des drapeaux 🚩 sont modifiables dans l'application, avec des valeurs par défaut documentées.
- **Robustesse** : l'application gère les petits effectifs (avertissement si l'effectif est insuffisant pour la TRI) et les erreurs de convergence de `mirt`.
- **Confidentialité** : les données des étudiants sont traitées localement et ne sont pas conservées après la session.
- **Reproductibilité** : les versions des packages sont figées (`renv`).
- **Performance** : l'analyse complète d'environ 500 étudiants × 20 CE prend moins d'une minute.

## 6. Architecture technique proposée

| Besoin | Package(s) |
|---|---|
| Interface | `shiny`, `bslib` |
| Lecture des fichiers | `readxl`, `readODS`, `readr` |
| Manipulation | `dplyr`, `tidyr` |
| TCT | `psych` (alpha, statistiques d'items) |
| TRI | `mirt` |
| Graphiques | `ggplot2`, `plotly` (heatmap et CCI interactives) |
| Tableaux | `DT` |
| Rapport PDF | `rmarkdown` / `quarto` paramétré |
| Export ODS/XLSX | `writexl` / `openxlsx`, `readODS::write_ods` |

**Organisation du code :** un module Shiny par étape (`mod_etape0.R` … `mod_etape5.R`), avec un objet réactif partagé qui porte les données préparées et les modèles.

## 7. Livrables

1. L'application Shiny (code source).
2. Un gabarit de fichier d'entrée.
3. Un modèle de rapport PDF.
4. Un jeu de données fictif pour tester l'application.
5. Un court guide d'utilisation.

## 8. Points à clarifier

| # | Point | Question |
|---|---|---|
| 1 | Étape 0, « Fichier XXX → l'étape 2 » | Le fichier préparé alimente-t-il l'étape 1 (TCT) ou directement l'étape 2 (TRI) ? |
| 2 | Étape 0, « Suppression des 0 et 100 % » | S'agit-il des étudiants, des CE, ou des deux ? Faut-il les supprimer ou seulement les signaler ? |
| 3 | Étape 2, « maj DP » | Que signifie « DP » ? |
| 4 | Étape 4, « Passer à l'onglet 7 » | Le plan compte 6 étapes (0 à 5). Existe-t-il un onglet 6 ou 7 prévu (par exemple, comparaison des groupes) ? |
| 5 | Modèle TRI | GRM, GPCM ou Rasch/PCM (Infit/Outfit renvoient plutôt à une approche Rasch) ? |
| 6 | Compétences | Faut-il un modèle unidimensionnel ou un modèle multidimensionnel (une dimension par compétence) ? |
| 7 | Groupes | Faut-il des analyses par groupe (comparaisons, fonctionnement différentiel des items) ? |
| 8 | Image jointe | L'image référencée dans les notes (`Pasted image 20261209081502.png`) n'a pas été transmise. |
