# Base de règles de l'assistant d'interprétation (niveau 1)

*Version_Two_alpha.* Les seuils cités sont les valeurs par défaut. On peut les modifier dans **Réglages**. Le code des règles se trouve dans `R/assistant_regles.R`.

| Règle | Étape | Condition | Constat et piste | Justification |
|---|---|---|---|---|
| R0.1 — Scores extrêmes | 0 | Étudiant au niveau minimal ou maximal à tous les CE | Position non estimable précisément ; décider de conserver ou d'exclure | En maximum de vraisemblance, θ est infini pour ces cas ; l'estimation EAP reste peu informative |
| R0.2 — Variance nulle | 0 | Tous les étudiants au même niveau pour un CE | Critère non analysable ; vérifier la saisie ou revoir son exigence | Sans variance, la corrélation et les paramètres TRI ne peuvent pas être estimés |
| R0.3 — Niveau jamais utilisé | 0 | Un niveau a un effectif nul dans un CE | Fusionner avec un niveau adjacent ou reformuler son descripteur | Un seuil TRI n'est pas estimable sans observation |
| R0.4 — Code inconnu | 0 | Valeur hors de l'échelle | Corriger le fichier source et le déposer de nouveau | Erreur de saisie |
| R1.1 — Facile et peu discriminant | 1 | Difficulté > 0,90 et r item-reste < 0,20 | Relever l'exigence du niveau supérieur ou fusionner les niveaux inférieurs | Un effet plafond réduit la discrimination |
| R1.2 — Trop facile | 1 | Difficulté > 0,90 | Rendre le niveau supérieur plus exigeant | Effet plafond |
| R1.3 — Trop difficile | 1 | Difficulté < 0,20 | Vérifier que la tâche permet de démontrer le critère | Effet plancher |
| R1.4 — Discrimination faible | 1 | r item-reste < 0,20 | Le critère mesure peut-être autre chose ; relire ses descripteurs | Seuil usuel en TCT (Ebel) |
| R1.5 — Alpha si retiré | 1 | Alpha si retiré > alpha + 0,01 | Vérifier l'appartenance du critère à la compétence | Le critère réduit la cohérence interne |
| R2.1 — Compétences indistinctes | 2 | Corrélation latente > 0,90 | Regrouper les compétences ou différencier leurs critères | Validité discriminante insuffisante |
| R2.2 — Fidélité faible | 2 | Fidélité marginale < 0,70 | Ajouter des critères ou améliorer leur discrimination | Seuil usuel pour un usage formatif |
| R2.3 — Trop peu de critères | 2 | Compétence mesurée par moins de 3 CE | Ajouter des critères | Une dimension avec moins de 3 indicateurs est mal identifiée |
| R3.1 — Discrimination TRI faible | 3 | a < 0,65 | Vérifier le rattachement du critère et la clarté de ses descripteurs | Baker (2001) : discrimination faible en dessous de 0,65 |
| R3.2 — Niveaux peu distincts | 3 | Écart entre seuils consécutifs < 0,30, ou niveau jamais le plus probable | Reformuler les descripteurs pour mieux marquer la progression, ou fusionner les niveaux | Dans le GRM, une catégorie non dominante apporte peu d'information |
| R3.3 — Mauvais ajustement | 3 | S-X² avec p ajusté < 0,05, ou Infit/Outfit hors de [0,7 ; 1,3] | Vérifier la cohérence de l'application du critère entre correcteurs | Orlando et Thissen (2000) ; seuils Infit/Outfit issus de la tradition Rasch |
| R3.4 — FDI important | 3 | p ajusté < 0,05 et taille d'effet ≥ 0,10 | Vérifier les consignes, les correcteurs et les conditions de passation selon le groupe | Un écart de scores attendus à θ égal indique un biais potentiel |
