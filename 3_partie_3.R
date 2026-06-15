

#Question 11. Résumé Dplyr

tableau_resume <- donnees_ventes %>%
  group_by(region, categorie) %>%
  summarise(
    ca_total = sum(ca),
    prix_moyen = mean(prix_unitaire),
    nb_transactions = n(),
    .groups = 'drop'
  ) %>%
  arrange(desc(ca_total))

#Question 12. Pivotage avec Tidyr

# Passage au format large
format_large <- tableau_resume %>%
  select(region, categorie, ca_total) %>%
  pivot_wider(names_from = categorie, values_from = ca_total)

# Retour au format long
format_long <- format_large %>%
  pivot_longer(cols = -region, names_to = "categorie", values_to = "ca_total")

#Question 13. Calculs via Purrr

liste_produits <- donnees_ventes %>% group_split(produit)
noms_produits <- map_chr(liste_produits, ~ unique(.x$produit))

stats_produits <- map(liste_produits, ~ list(
  moyenne = mean(.x$prix_unitaire),
  ecart_type = sd(.x$prix_unitaire)
)) %>% set_names(noms_produits)

#Question 14. Clients présents dans toutes les régions

clients_omnipresents <- donnees_ventes %>%
  group_by(client_id) %>%
  summarise(n_regions = n_distinct(region)) %>%
  filter(n_regions == 4) %>%
  pull(client_id)

#Question 15. Variable de performance conditionnelle

donnees_ventes <- donnees_ventes %>%
  mutate(performance = case_when(
    ca < 100 ~ "Faible",
    ca >= 100 & ca <= 500 ~ "Moyen",
    ca > 500 ~ "Élevé"
  ))

# Répartition en pourcentage par région
donnees_ventes %>%
  count(region, performance) %>%
  group_by(region) %>%
  mutate(pourcentage = (n / sum(n)) * 100)

