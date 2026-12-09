# Version_Two_alpha — Analyse d'une grille d'évaluation descriptive

Application R Shiny qui met en œuvre le cahier des charges (`../Cahier_des_charges.Rmd`).

## Lancer l'application

Dans Positron ou RStudio, ouvrez `app.R` et cliquez sur **Run App**. Vous pouvez aussi lancer cette commande depuis la console R :

```r
shiny::runApp("Version_Two_alpha")
```

Pour tester l'application, utilisez `donnees/exemple_grille.xlsx`. Ce jeu de données fictif compte 240 étudiants, 10 critères, 3 compétences et 2 groupes, avec des cas problèmes volontaires. Pour le régénérer, exécutez `source("donnees/creer_exemples.R")` depuis ce dossier.

### Packages requis

`shiny`, `bslib`, `ggplot2`, `DT`, `readxl`, `readODS`, `readr`, `mirt`, `openxlsx`, `rmarkdown`, `knitr`, `htmltools`, `jsonlite`, `zip`.

Le package `ellmer` est facultatif. Il n'est nécessaire que pour le niveau 2 de l'assistant (IA).

### PDF

Les PDF sont produits en imprimant le rapport HTML avec Chrome ou Edge en mode headless, sans passer par LaTeX. Si aucun de ces navigateurs n'est trouvé, utilisez le format HTML ou définissez la variable `CHROME_PATH`.

## Déroulement

| Étape | Contenu |
|---|---|
| 0 · Données | Dépôt, rapport de structure, distribution des niveaux, **cas problèmes** (étudiants et critères), exclusions **avec confirmation**, validation |
| 1 · TCT | Difficulté, corrélation item-reste, alpha (global, par compétence, si retiré), drapeaux |
| 2 · TRI : modèle | GRM, **une dimension par compétence** (dimensions corrélées) ; a, b, SE, IC ; S-X², Infit/Outfit ; fidélité marginale ; information ; M2 et comparaison avec le modèle unidimensionnel sur demande |
| 3 · TRI : critères | CCI, critères problématiques, **FDI par groupe** (si des groupes sont identifiés) |
| 4 · Scores | Heatmap, formats de scores au choix (brut, %, par compétence, θ et SE, θ sur 100) |
| 5 · Rapports | 5.1 Rapport sur la qualité (synthèse, recommandations, retours en arrière) · 5.2 Rapport enseignant (PDF/HTML) et fichiers XLSX/ODS · 5.3 Rapports étudiants (ZIP, HTML ou PDF) |

Le **mode rapide** se trouve à l'étape 0, une fois les données validées. Il exécute les étapes 1 à 4 avec les réglages par défaut et mène directement au rapport sur la qualité.

## Règles de fonctionnement

- **Aucune exclusion automatique.** Toute exclusion d'un étudiant ou d'un critère passe par une confirmation qui nomme chaque cas. Une exclusion peut être annulée, et toutes les décisions sont consignées dans le journal.
- **Aucun recalcul en silence.** Si les données changent, les étapes déjà calculées sont marquées « à recalculer ». L'utilisateur doit relancer l'analyse lui-même.
- **Seuils modifiables.** Les seuils des drapeaux 🚩 se règlent dans **Réglages**, en haut à droite.

## Assistant d'interprétation

- **Niveau 1, à règles (actif par défaut).** Il affiche un encadré « Interprétation » à chaque étape. Les règles sont documentées dans `docs/regles_assistant.md`.
- **Niveau 2, IA (optionnel, désactivé par défaut).**
  - Il utilise Claude Haiku 5.5 via `ellmer`.
  - Pour l'activer :
    1. Installez `ellmer` : `install.packages("ellmer")`.
    2. Ajoutez la ligne `ANTHROPIC_API_KEY=…` dans `.Renviron`, jamais dans le code.
    3. Utilisez l'interrupteur **Assistant IA**.
  - Seuls les statistiques agrégées et les libellés de la grille sont envoyés. La requête est affichée avant chaque envoi.
  - **Budget : 10 $ US par mois pour l'ensemble de l'application.** Le compteur commun est conservé dans `donnees_app/budget_llm.json` et se remet à zéro le 1er de chaque mois.
  - Pour changer le plafond ou remettre le compteur à zéro, l'administrateur exécute ce code dans la console R, depuis ce dossier :

    ```r
    source("R/config.R"); source("R/utils_donnees.R"); source("R/assistant_llm.R")
    admin_budget(plafond = 10)            # changer le plafond
    admin_budget(remettre_a_zero = TRUE)  # remettre le compteur du mois à zéro
    ```

  - Fixez aussi une limite de dépenses du côté du compte Anthropic, avec une clé réservée à l'application.

## Organisation du code

```
app.R                      interface générale, états des étapes, navigation, réglages
R/config.R                 configuration (modèle LLM, tarifs, budget) et seuils par défaut
R/utils_donnees.R          lecture, structure, recodage, cas problèmes (étape 0)
R/utils_tct.R              TCT (étape 1)
R/utils_tri.R              GRM, ajustement, θ, courbes, drapeaux, FDI (étapes 2-3)
R/utils_scores.R           scores et heatmap (étape 4)
R/utils_rapports.R         exportations, rapport enseignant, rapports étudiants (étape 5)
R/assistant_regles.R       assistant niveau 1
R/assistant_llm.R          assistant niveau 2 et budget mensuel partagé
R/ui_etapes.R              interface des étapes
R/serveur_*.R              logique serveur par étape
rapports/                  gabarit du rapport enseignant et feuille de style d'impression
donnees/                   gabarit et jeu de données fictif
```

## Limites connues (version alpha)

- Toutes les colonnes doivent utiliser la même échelle de niveaux.
- L'intégration du niveau 2 (IA) n'a pas été testée, car `ellmer` n'était pas installé sur la machine de développement.
- Le FDI est testé compétence par compétence, avec un GRM multigroupe unidimensionnel. C'est équivalent sous la structure simple. Comptez environ 1 minute pour 9 critères et 240 étudiants.
- Les erreurs-types des seuils b sont approximées par la méthode delta, sans la covariance entre a et d.
