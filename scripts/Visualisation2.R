# Rechargement des données indispensables
donnees <- read.csv("data/ventes.csv", stringsAsFactors = FALSE)
donnees$date <- as.Date(donnees$date)
# Charger les packages requis pour les graphiques
library(tidyverse)
library(viridis)
library(plotly)

# On s'assure que les données CA avec les mois créées en Partie 1 sont prêtes
# Si besoin, on recrée rapidement les variables temporelles :
donnees_ca <- donnees %>%
  mutate(
    chiffre_affaires = prix_unitaire * quantite,
    annee_mois = format(date, "%Y-%m")
  )

# --- Q6. Diagramme en barres empilées du CA par mois et catégorie ---
g6 <- ggplot(donnees_ca, aes(x = annee_mois, y = chiffre_affaires, fill = categorie)) +
  geom_bar(stat = "identity") +
  scale_fill_viridis_d(option = "viridis") +  # Palette viridis pour variables discrètes
  theme_minimal() +
  labs(
    title = "Évolution du Chiffre d'Affaires Mensuel par Catégorie",
    x = "Mois",
    y = "Chiffre d'Affaires (€)",
    fill = "Catégorie"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Incline les dates pour la lisibilité

print(g6)


# --- Q7. Boxplot interactif du Prix Unitaire par catégorie et région (avec Promo) ---
g7 <- ggplot(donnees_ca, aes(x = categorie, y = prix_unitaire, fill = promotion)) +
  geom_boxplot() +
  facet_wrap(~ region) +
  scale_fill_viridis_d(option = "plasma") + 
  theme_light() +
  labs(
    title = "Distribution des prix unitaires par catégorie, région et promotion",
    x = "Catégorie",
    y = "Prix Unitaire (€)",
    fill = "Promotion"
  )

# Transformation en graphique interactif Plotly (Zoom et infobulles automatiques)
ggplotly(g7)


# --- Q8. Graphique de dispersion avec facette par région et tendance LOESS ---
g8 <- ggplot(donnees_ca, aes(x = quantite, y = chiffre_affaires)) +
  geom_point(alpha = 0.4, color = "#21908C") + 
  geom_smooth(method = "loess", color = "red", se = FALSE) +
  facet_wrap(~ region) +
  theme_minimal() +
  labs(
    title = "Relation entre Quantité vendue et Chiffre d'Affaires par Région",
    x = "Quantité d'unités",
    y = "Chiffre d'Affaires (€)"
  )

# Rendre la dispersion interactive
ggplotly(g8)


library(ggcorrplot)

# --- Q9. Corrélogramme des variables quantitatives ---

# 1. Sélection des variables quantitatives
variables_quanti <- donnees_ca %>%
  select(prix_unitaire, quantite, chiffre_affaires)

# 2. Calcul de la matrice de corrélation
matrice_corr <- cor(variables_quanti)

# 3. Affichage du corrélogramme
g9 <- ggcorrplot(matrice_corr, 
                 hc.order = TRUE, 
                 type = "lower", # Affiche uniquement la moitié inférieure pour éviter les doublons
                 lab = TRUE,     # Affiche les coefficients textuels sur le graphique
                 lab_size = 4, 
                 colors = c("#440154FF", "#21908CFF", "#FDE725FF"), # Palette Viridis manuelle (violet, vert, jaune)
                 title = "Corrélogramme des variables quantitatives",
                 ggtheme = theme_minimal())

print(g9)


# --- Q10. Carte de chaleur (Geom_tile) du CA moyen par jour et mois ---

# 1. Préparation des données : extraction du jour de la semaine et du mois
donnees_heatmap <- donnees_ca %>%
  mutate(
    jour_semaine = weekdays(date),
    # Pour s'assurer que les jours et mois soient dans l'ordre chronologique et en français
    jour_semaine = factor(jour_semaine, levels = c("lundi", "mardi", "mercredi", "jeudi", "vendredi", "samedi", "dimanche")),
    nom_mois = format(date, "%B")
  ) %>%
  group_by(nom_mois, jour_semaine) %>%
  summarise(CA_Moyen = mean(chiffre_affaires), .groups = 'drop')

# 2. Construction de la heatmap
g10 <- ggplot(donnees_heatmap, aes(x = jour_semaine, y = nom_mois, fill = CA_Moyen)) +
  geom_tile(color = "white") + # Ajoute une fine bordure blanche entre les cases
  scale_fill_viridis_c(option = "magma") + # Palette magma 
  theme_minimal() +
  labs(
    title = "Carte de chaleur : Chiffre d'Affaires Moyen",
    subtitle = "Analyse par jour de la semaine et par mois",
    x = "Jour de la semaine",
    y = "Mois",
    fill = "CA Moyen (€)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(g10)