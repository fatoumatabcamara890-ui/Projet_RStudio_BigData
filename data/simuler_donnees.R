# --- SCRIPT DE SIMULATION DES DONNÉES DE VENTE ---
# Ce script génère le fichier 'ventes.csv' requis pour le projet

set.seed(42) # Pour que les données soient identiques à chaque génération
n <- 2500    # Nombre de transactions simulées sur 2 ans

# 1. Génération des variables de base
dates <- seq(from = as.Date("2024-01-01"), to = as.Date("2025-12-31"), by = "day")
date_simulee <- sample(dates, n, replace = TRUE)

produits_cats <- data.frame(
  produit = c("Ordinateur", "Smartphone", "Tablette", "Bureau", "Chaise", "Lampe", "Cahier", "Stylo", "Classeur"),
  categorie = c("A", "A", "A", "B", "B", "B", "C", "C", "C"),
  prix_base = c(800, 500, 300, 150, 80, 30, 5, 2, 4)
)

indices_produits <- sample(1:nrow(produits_cats), n, replace = TRUE)
produit_simule <- produits_cats$produit[indices_produits]
categorie_simulee <- produits_cats$categorie[indices_produits]
prix_base_simule <- produits_cats$prix_base[indices_produits]

# 2. Ajout d'une légère variation sur les prix unitaires
prix_unitaire <- round(prix_base_simule * runif(n, 0.9, 1.1), 2)

# 3. Quantités, Régions, Clients et Promotions
quantite <- sample(1:5, n, replace = TRUE, prob = c(0.5, 0.3, 0.12, 0.05, 0.03))
region <- sample(c("Nord", "Sud", "Est", "Ouest"), n, replace = TRUE)
client_id <- paste0("CLT", sprintf("%04d", sample(1:300, n, replace = TRUE)))
promotion <- sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.25, 0.75))

# 4. Assemblage du data frame
df_ventes <- data.frame(
  date = date_simulee,
  produit = produit_simule,
  categorie = categorie_simulee,
  prix_unitaire = prix_unitaire,
  quantite = quantite,
  region = region,
  client_id = client_id,
  promotion = promotion,
  stringsAsFactors = FALSE
)

# 5. Exportation automatique dans le dossier 'data'
# (Création du dossier si jamais il n'existe pas)
if(!dir.exists("data")) dir.create("data")
write.csv(df_ventes, "data/ventes.csv", row.names = FALSE)

cat("Félicitations ! Le fichier 'data/ventes.csv' a été généré avec succès.\n")

