
library(plotly)
library(viridis)

#Question 6. Diagramme en barres empilées (CA par mois et catégorie)

g6 <- donnees_ventes %>%
  mutate(mois = format(date, "%Y-%m")) %>%
  group_by(mois, categorie) %>%
  summarise(ca_total = sum(ca), .groups = 'drop') %>%
  ggplot(aes(x = mois, y = ca_total, fill = categorie)) +
  geom_bar(stat = "identity") +
  scale_fill_viridis_d(option = "viridis") +
  theme_minimal() +
  labs(title = "Chiffre d'Affaires Mensuel par Catégorie", x = "Mois", y = "CA (€)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(g6)

#Question 7. Boxplot interactif du Prix Unitaire

g7 <- ggplot(donnees_ventes, aes(x = categorie, y = prix_unitaire, fill = promotion)) +
  geom_boxplot() +
  facet_wrap(~region) +
  theme_minimal()

ggplotly(g7) # Passage à l'infobulle interactive

#Question 8. Graphique de dispersion facetté

g8 <- ggplot(donnees_ventes, aes(x = quantite, y = ca)) +
  geom_point(alpha = 0.4, aes(text = paste("Client:", client_id))) +
  geom_smooth(method = "loess", color = "red") +
  facet_wrap(~region) +
  theme_minimal()

ggplotly(g8, tooltip = "text")

#Question 9. Corrélogramme

library(ggcorrplot)
matrice_corr <- donnees_ventes %>% 
  select(prix_unitaire, quantite, ca) %>% 
  cor()

ggcorrplot(matrice_corr, hc.order = TRUE, type = "lower", lab = TRUE)

#Question 10. Carte de chaleur (Heatmap) temporelle

donnees_ventes %>%
  mutate(
    jour_semaine = wday(date, label = TRUE, locale = "fr_FR.UTF-8"),
    mois = month(date, label = TRUE, locale = "fr_FR.UTF-8")
  ) %>%
  group_by(jour_semaine, mois) %>%
  summarise(ca_moyen = mean(ca), .groups = 'drop') %>%
  ggplot(aes(x = mois, y = jour_semaine, fill = ca_moyen)) +
  geom_tile() +
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "Heatmap du CA Moyen", x = "Mois", y = "Jour de la semaine")
