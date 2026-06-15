# ==============================================================================
# PARTIE 3 : UTILISATION DES FONCTIONS PRÉDÉFINIES
# ==============================================================================

library(tidyverse)

# 1. recharger les données 
donnees <- read.csv("data/ventes.csv", stringsAsFactors = FALSE)
donnees$date <- as.Date(donnees$date)
donnees_ca <- donnees %>% mutate(chiffre_affaires = prix_unitaire * quantite)


# --- Q11. Résumé par Région et Catégorie avec dplyr ---
tableau_resume <- donnees_ca %>%
  group_by(region, categorie) %>%
  summarise(
    CA_Total = sum(chiffre_affaires),
    Prix_Moyen = mean(prix_unitaire),
    Nombre_Transactions = n(),
    .groups = 'drop'
  ) %>%
  arrange(desc(CA_Total)) # Classement par CA décroissant

cat("--- Q11 : TABLEAU RÉSUMÉ ---\n")
print(tableau_resume)


# --- Q12. Pivots avec tidyr (Format Large puis Long) ---

# Passage au format large : une colonne de CA par catégorie
tableau_large <- tableau_resume %>%
  select(region, categorie, CA_Total) %>%
  pivot_wider(names_from = categorie, values_from = CA_Total, names_prefix = "CA_Cat_")

cat("\n--- Q12 : FORMAT LARGE ---\n")
print(tableau_large)

# Retour au format long
tableau_long <- tableau_large %>%
  pivot_longer(
    cols = starts_with("CA_Cat_"), 
    names_to = "categorie", 
    values_to = "CA_Total"
  ) %>%
  mutate(categorie = str_remove(categorie, "CA_Cat_")) # Nettoyage du préfixe

cat("\n--- Q12 : RETOUR AU FORMAT LONG ---\n")
print(tableau_long)


# --- Q13. Calculs fonctionnels avec purrr (map) ou lapply ---
# Calcul de la moyenne et de l'écart-type du prix unitaire par produit
liste_produits <- donnees_ca %>% 
  split(.$produit) %>% 
  map(~ list(
    moyenne = mean(.x$prix_unitaire),
    ecart_type = sd(.x$prix_unitaire)
  ))

cat("\n--- Q13 : EXTRAIT DE LA LISTE DES PRODUITS (purrr::map) ---\n")
print(head(liste_produits, 2))


# --- Q14. Clients présents dans TOUTES les régions ---
clients_toutes_regions <- donnees_ca %>%
  group_by(client_id) %>%
  summarise(nb_regions_distinctes = n_distinct(region)) %>%
  filter(nb_regions_distinctes == 4) %>%
  pull(client_id) # Extrait directement sous forme de vecteur

cat("\n--- Q14 : NOMBRE DE CLIENTS AYANT ACHETÉ PARTOUT ---\n")
cat("Nombre de clients trouvés :", length(clients_toutes_regions), "\n")


# --- Q15. Variable de performance avec case_when & Répartition par Région ---
donnees_performance <- donnees_ca %>%
  mutate(performance = case_when(
    chiffre_affaires < 100 ~ "Faible",
    chiffre_affaires >= 100 & chiffre_affaires <= 500 ~ "Moyen",
    chiffre_affaires > 500 ~ "Élevé"
  ))

repartition_performance <- donnees_performance %>%
  group_by(region, performance) %>%
  summarise(Nombre = n(), .groups = 'drop_last') %>%
  mutate(Pourcentage = round((Nombre / sum(Nombre)) * 100, 2))

cat("\n--- Q15 : RÉPARTITION DE LA PERFORMANCE PAR RÉGION ---\n")
print(repartition_performance)