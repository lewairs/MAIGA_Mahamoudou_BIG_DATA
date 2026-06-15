


# --- Chargement des packages de base ---
library(tidyverse)
library(FactoMineR)
library(factoextra)

# Importation du fichier simulé
donnees_ventes <- read_csv("ventes.csv") %>% 
  mutate(ca = prix_unitaire * quantite) # Création de la variable Chiffre d'Affaires

# Question 1. Importation et résumé statistique

str(donnees_ventes)
summary(donnees_ventes)
colSums(is.na(donnees_ventes)) # Vérification des valeurs manquantes

# Question 2. Chiffre d'affaires mensuel et Saisonnalité

ca_mensuel <- donnees_ventes %>%
  mutate(mois = format(date, "%Y-%m")) %>%
  group_by(mois, region) %>%
  summarise(ca_total = sum(ca), .groups = 'drop')

# Test d'ANOVA pour voir si le CA varie significativement selon la région/mois
modele_saison <- aov(ca_total ~ region, data = ca_mensuel)
summary(modele_saison)

# Question 3. Régression linéaire multiple

modele_regression <- lm(ca ~ categorie + region + promotion, data = donnees_ventes)
summary(modele_regression)
# Analyse des résidus
par(mfrow=c(2,2))
plot(modele_regression)

# Question 4. Classification Ascendante Hiérarchique (CAH)

profils_clients <- donnees_ventes %>%
  group_by(client_id) %>%
  summarise(
    montant_total = sum(ca),
    nb_transactions = n(),
    diversite_cat = n_distinct(categorie)
  )

# Centrage-réduction et calcul de la CAH
clients_scaled <- scale(profils_clients[, -1])
d_matrix <- dist(clients_scaled, method = "euclidean")
cah_ward <- hclust(d_matrix, method = "ward.D2")

# Découpage en 3 groupes
groupes_clients <- cutree(cah_ward, k = 3)
profils_clients$cluster <- as.factor(groupes_clients)

# Question 5. Analyse en Composantes Principales (ACP)

acp_region <- donnees_ventes %>%
  group_by(region) %>%
  summarise(
    CA_Total = sum(ca),
    Prix_Moyen = mean(prix_unitaire),
    Quantite_Totale = sum(quantite)
  ) %>%
  column_to_rownames("region")

res_acp <- PCA(acp_region, graph = FALSE)
fviz_pca_biplot(res_acp, repel = TRUE) # Visualisation des deux premiers axes
