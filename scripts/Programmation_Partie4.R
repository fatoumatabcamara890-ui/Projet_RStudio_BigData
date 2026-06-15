# ==============================================================================
# PARTIE 4 : PROGRAMMATION R (FONCTIONS & SIMULATION)
# ==============================================================================

library(tidyverse)

# 1. Toujours recharger nos données
donnees <- read.csv("data/ventes.csv", stringsAsFactors = FALSE)
donnees$date <- as.Date(donnees$date)
donnees_ca <- donnees %>% mutate(chiffre_affaires = prix_unitaire * quantite)


# --- Q16 & Q17. Fonction personnalisée d'extraction de KPI avec gestion des erreurs ---

calculer_kpi_client <- function(data, id_client) {
  
  # Q17. Gestion des erreurs réglementaire (Vérification si le client existe)
  if (!(id_client %in% data$client_id)) {
    stop(paste("Erreur : L'identifiant client", id_client, "est introuvable dans la base de données !"))
  }
  
  # Filtrage des données pour le client spécifié
  client_data <- data %>% filter(client_id == id_client)
  
  # Calcul des indicateurs
  kpi <- list(
    client_id = id_client,
    ca_total = sum(client_data$chiffre_affaires),
    panier_moyen = mean(client_data$chiffre_affaires),
    produit_prefere = client_data %>% 
      count(produit) %>% 
      arrange(desc(n)) %>% 
      slice(1) %>% 
      pull(produit)
  )
  
  return(kpi)
}

# Test de la fonction (Affiche le résultat pour le client CLT0001)
cat("--- Q16 & Q17 : TEST DE LA FONCTION CLIENT ---\n")
tryCatch({
  print(calculer_kpi_client(donnees_ca, "CLT0001"))
}, error = function(e) { print(e$message) })


# --- Q18 & Q19. Simulation de Monte-Carlo pour prédire le CA futur ---

simuler_monte_carlo <- function(data, n_simulations = 1000, n_jours_futurs = 30) {
  
  # 1. Calculer le CA quotidien historique pour obtenir la moyenne et l'écart-type
  ca_quotidien <- data %>%
    group_by(date) %>%
    summarise(CA_Jour = sum(chiffre_affaires))
  
  mu <- mean(ca_quotidien$CA_Jour)
  sigma <- sd(ca_quotidien$CA_Jour)
  
  # 2. Matrice pour stocker les simulations (Lignes = Jours futurs, Colonnes = Simulations)
  resultats_simu <- matrix(0, nrow = n_jours_futurs, ncol = n_simulations)
  
  # Q18. Structure itérative (Boucle pour les simulations)
  for (i in 1:n_simulations) {
    # On simule 'n_jours_futurs' en suivant une loi normale basée sur l'historique
    resultats_simu[, i] <- rnorm(n_jours_futurs, mean = mu, sd = sigma)
  }
  
  # 3. Calcul du CA cumulé final pour chaque simulation
  ca_cumule_final <- colSums(resultats_simu)
  
  # Intervalle de confiance à 95%
  intervalle_confiance <- quantile(ca_cumule_final, probs = c(0.025, 0.975))
  
  # Retourner les résultats sous forme de liste
  return(list(
    ca_moyen_predit = mean(ca_cumule_final),
    ic_bas = intervalle_confiance[1],
    ic_haut = intervalle_confiance[2],
    toutes_simulations = ca_cumule_final
  ))
}

# Lancement de la simulation de Monte-Carlo
cat("\n--- Q18 & Q19 : RÉSULTATS DE LA SIMULATION DE MONTE-CARLO (30 jours futurs) ---\n")
resultats_mc <- simuler_monte_carlo(donnees_ca, n_simulations = 2000, n_jours_futurs = 30)

cat("Chiffre d'Affaires moyen attendu sur les 30 prochains jours :", round(resultats_mc$ca_moyen_predit, 2), "€\n")
cat("Intervalle de confiance à 95% : [", round(resultats_mc$ic_bas, 2), "€ ;", round(resultats_mc$ic_haut, 2), "€ ]\n")


# --- Q20. Graphique de la distribution des simulations ---
# Transformation en data frame pour ggplot2
df_mc <- data.frame(CA_Simule = resultats_mc$toutes_simulations)

g20 <- ggplot(df_mc, aes(x = CA_Simule)) +
  geom_histogram(aes(y = ..density..), bins = 40, fill = "#35B779FF", color = "white", alpha = 0.7) +
  geom_density(color = "red", size = 1) +
  geom_vline(xintercept = resultats_mc$ca_moyen_predit, color = "blue", linetype = "dashed", size = 1) +
  theme_minimal() +
  labs(
    title = "Simulation de Monte-Carlo : Distribution du CA futur cumulé",
    subtitle = "Prévision sur 30 jours (2000 simulations)",
    x = "Chiffre d'Affaires cumulé (€)",
    y = "Densité"
  )

print(g20)