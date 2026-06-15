# ==============================================================================
# PARTIE 1 : ANALYSE DE DONNÉES ET STATISTIQUES AVANCÉES
# ==============================================================================

# Chargement des packages nécessaires
library(tidyverse)
library(car) # Pour le test de Levene (homoscédasticité)

# Importation du jeu de données
donnees <- read.csv("data/ventes.csv", stringsAsFactors = FALSE)
donnees$date <- as.Date(donnees$date) # Conversion de la variable date au bon format

# --- Q1. Résumé statistique complet ---
cat("--- STRUCTURE DES DONNÉES ---\n")
str(donnees)

cat("\n--- RÉSUMÉ STATISTIQUE ---\n")
summary(donnees)

cat("\n--- VÉRIFICATION DES VALEURS MANQUANTES ---\n")
print(colSums(is.na(donnees)))


# --- Q2. Chiffre d'affaires mensuel par région et test de saisonnalité ---

# 1. Ajout de la variable Chiffre d'Affaires (CA) et extraction du Mois/Année
donnees_ca <- donnees %>%
  mutate(
    chiffre_affaires = prix_unitaire * quantite,
    annee_mois = format(date, "%Y-%m"),
    mois = format(date, "%m") 
  )

# 2. Calcul du CA mensuel par région
ca_mensuel_region <- donnees_ca %>%
  group_by(annee_mois, mois, region) %>%
  summarise(CA_Total = sum(chiffre_affaires), .groups = 'drop')

print("\n--- EXTRAIT DU CA MENSUEL PAR RÉGION ---")
print(head(ca_mensuel_region, 10))

# 3. Test statistique pour la saisonnalité 
# Vérification de la normalité des résidus sur le CA
shapiro_test <- shapiro.test(ca_mensuel_region$CA_Total)
cat("\n--- TEST DE NORMALITÉ (Shapiro-Wilk) ---\n")
print(shapiro_test)

# Si la p-value de Shapiro < 0.05, les données ne suivent pas une loi normale.
# On utilise alors le test non-paramétrique de Kruskal-Wallis pour la saisonnalité :
kruskal_test <- kruskal.test(CA_Total ~ mois, data = ca_mensuel_region)
cat("\n--- TEST DE KRUSKAL-WALLIS (Saisonnalité par mois) ---\n")
print(kruskal_test)


# --- Q3. Régression linéaire multiple ---

# 1. Ajustement du modèle de régression linéaire multiple
modele_reg <- lm(chiffre_affaires ~ categorie + region + promotion, data = donnees_ca)

# 2. Affichage des coefficients et des statistiques du modèle
cat("\n--- RÉSULTATS DE LA RÉGRESSION LINÉAIRE MULTIPLE ---\n")
summary(modele_reg)

# 3. Analyse de la qualité du modèle (Analyse des résidus)
# Graphique diagnostique pour vérifier les résidusa
par(mfrow = c(2, 2)) # Divise l'écran graphique en 4
plot(modele_reg)
par(mfrow = c(1, 1)) # Réinitialise l'affichage graphique

# --- Q4. Classification Ascendante Hiérarchique (CAH) ---

# 1. Agrégation des données par client
profil_clients <- donnees_ca %>%
  group_by(client_id) %>%
  summarise(
    Montant_Total = sum(chiffre_affaires),
    Nb_Transactions = n(),
    Diversite_Categories = n_distinct(categorie),
    .groups = 'drop'
  )

# 2. Standardisation des variables quantitatives 
clients_scal <- scale(profil_clients[, c("Montant_Total", "Nb_Transactions", "Diversite_Categories")])
rownames(clients_scal) <- profil_clients$client_id

# 3. Calcul de la matrice des distances (Euclidienne) et calcul du dendrogramme (Méthode de Ward)
distance <- dist(clients_scal, method = "euclidean")
cah_modele <- hclust(distance, method = "ward.D2")

# 4. Affichage du dendrogramme pour visualiser les groupes
plot(cah_modele, labels = FALSE, main = "Dendrogramme de la CAH des clients", xlab = "Clients", sub = "")

# 5. Découpage en 3 groupes 
groupes <- cutree(cah_modele, k = 3)

# 6. Ajout des groupes au profil des clients et analyse des profils moyens
profil_clients$Cluster <- as.factor(groupes)

profil_clusters <- profil_clients %>%
  group_by(Cluster) %>%
  summarise(
    Effectif = n(),
    Montant_Moyen = mean(Montant_Total),
    Transactions_Moyennes = mean(Nb_Transactions),
    Diversite_Moyenne = mean(Diversite_Categories)
  )

cat("\n--- DESCRIPTION DES PROFILS DES CLUSTERS (CAH) ---\n")
print(profil_clusters)

# Installe ces packages si tu ne les as pas encore :
# install.packages(c("FactoMineR", "factoextra"))

library(FactoMineR)
library(factoextra)

# --- Q5. Analyse en Composantes Principales (ACP) par Région ---

# 1. Agrégation des données quantitatives par région
profil_regions <- donnees_ca %>%
  group_by(region) %>%
  summarise(
    CA_Total = sum(chiffre_affaires),
    Transactions = n(),
    Prix_Unitaire_Moyen = mean(prix_unitaire),
    Quantite_Moyenne = mean(quantite),
    Clients_Uniques = n_distinct(client_id),
    .groups = 'drop'
  )

# 2. Transformer la colonne region en lignes (rownames) pour l'ACP
profil_regions_acp <- as.data.frame(profil_regions)
rownames(profil_regions_acp) <- profil_regions_acp$region
profil_regions_acp$region <- NULL # On retire la colonne textuelle

# 3. Exécution de l'ACP (les données sont centrées et réduites par défaut)
res_acp <- PCA(profil_regions_acp, graph = FALSE)

# 4. Affichage des variances expliquées par les axes (Scree plot)
cat("\n--- POURCENTAGE DE VARIANCE PAR AXE ---\n")
print(res_acp$eig)

# 5. Graphique des variables (Cercle des corrélations)
fviz_pca_var(res_acp, col.var = "contrib", 
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE, title = "Cercle des corrélations - Variables")

# 6. Graphique des individus (Les Régions)
fviz_pca_ind(res_acp, col.ind = "cos2", 
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE, title = "Nuage des individus - Régions")