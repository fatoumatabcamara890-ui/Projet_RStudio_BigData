📊 Projet RStudio Big Data - Fatoumata B. CAMARA
Ce dépôt contient l'intégralité du projet d'analyse de données, de modélisation et de déploiement d'outils interactifs développé dans le cadre de la formation L2 Big Data.

📂 Structure du Projet
Voici l'organisation réelle des fichiers et dossiers au sein de ce projet :

Projet_RStudio_BigData.Rproj : Le fichier de projet RStudio principal permettant de configurer automatiquement l'environnement et les chemins de travail.
data/ : Dossier contenant le fichier de données brutes utilisé pour toutes les analyses (ventes.csv je l'ai déplacer dans le dossier shiny).
rapport/ : Contient le fichier R Markdown principal (Rapport_ANALYSE.Rmd) qui fusionne le code R, les modélisations (Régression, CAH, ACP, Monte-Carlo) et les interprétations textuelles.
scripts/ : Contient les scripts R de travail pour les traitements de données et les tests algorithmiques.
shiny_app/ : Dossier dédié à l'application web interactive. Il contient le code moteur (app.R) ainsi qu'une copie locale des données pour le serveur en ligne.
🚀 Comment lancer et tester le projet ?
Ouvrir le projet : Double-cliquez sur le fichier Projet_RStudio_BigData.Rproj pour ouvrir automatiquement RStudio au bon endroit.
Générer le rapport : Ouvrez le fichier rapport/Rapport_ANALYSE.Rmd et cliquez sur le bouton Knit pour compiler le rapport complet au format HTML/PDF.
Lancer le Tableau de Bord en local : Ouvrez le fichier shiny_app/app.R et cliquez sur Run App pour tester l'application interactive sur votre machine.
🌐 Application en ligne
L'application Shiny a été officiellement déployée sur internet et est accessible en direct à l'adresse suivante :
👉 https://fatoumata08.shinyapps.io/shiny_app/
