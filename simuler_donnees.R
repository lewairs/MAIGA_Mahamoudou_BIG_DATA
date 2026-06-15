# --- SCRIPT DE SIMULATION : simuler_donnees.R ---
library(tidyverse)

# Fixer la graine pour avoir toujours les mêmes données
set.seed(42)
n_transactions <- 5000

produits_par_categorie <- list(
  A = c("Ordinateur", "Smartphone", "Tablette", "Écran"),
  B = c("Chaise Bureau", "Bureau", "Lampe", "Armoire"),
  C = c("Café", "Thé", "Rame de papier", "Stylos")
)

dates_possibles <- seq(as.Date("2024-01-01"), as.Date("2025-12-31"), by = "day")

base_simulee <- tibble(
  date = sample(dates_possibles, n_transactions, replace = TRUE),
  categorie = sample(c("A", "B", "C"), n_transactions, replace = TRUE, prob = c(0.35, 0.40, 0.25)),
  region = sample(c("Nord", "Sud", "Est", "Ouest"), n_transactions, replace = TRUE, prob = c(0.3, 0.25, 0.25, 0.2)),
  client_id = sample(paste0("ID-", 1000:1250), n_transactions, replace = TRUE),
  promotion = sample(c("Oui", "Non"), n_transactions, replace = TRUE, prob = c(0.2, 0.8)),
  quantite = sample(1:10, n_transactions, replace = TRUE, prob = c(0.3, 0.25, 0.15, 0.1, 0.08, 0.05, 0.03, 0.02, 0.01, 0.01))
)

ventes <- base_simulee %>%
  rowwise() %>%
  mutate(
    produit = sample(produits_par_categorie[[categorie]], 1),
    prix_unitaire = case_when(
      categorie == "A" ~ round(runif(1, 150, 1200), 2),
      categorie == "B" ~ round(runif(1, 25, 250), 2),
      categorie == "C" ~ round(runif(1, 2, 30), 2)
    )
  ) %>%
  ungroup() %>%
  select(date, produit, categorie, prix_unitaire, quantite, region, client_id, promotion)

# Génération effective du fichier CSV
write_csv(ventes, "ventes.csv")
cat("Le fichier 'ventes.csv' a été créé avec succès !\n")