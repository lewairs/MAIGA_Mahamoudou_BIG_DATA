#Question 16. Fonction resume_region et boucle for

resume_region <- function(data, reg) {
  df_sub <- data %>% filter(region == reg)
  prod_favori <- df_sub %>% count(produit) %>% arrange(desc(n)) %>% slice(1) %>% pull(produit)
  
  return(list(
    ca_total = sum(df_sub$ca),
    produit_plus_vendu = prod_favori,
    clients_uniques = n_distinct(df_sub$client_id)
  ))
}

# Automatisation via une boucle
liste_global_regions <- list()
for(r in c("Nord", "Sud", "Est", "Ouest")) {
  liste_global_regions[[r]] <- resume_region(donnees_ventes, r)
}

#Question 17. Fonction test_normalite

test_normalite <- function(x) {
  test_res <- shapiro.test(sample(x, min(length(x), 5000))) # Limité à 5000 pour Shapiro
  if(test_res$p.value < 0.05) {
    warning("Attention : Les données ne suivent pas une loi normale (p-value < 0.05).")
    hist(x, prob = TRUE, col = "lightblue", main = "Densité empirique vs Normale")
    lines(density(x), col = "red", lwd = 2)
  }
  return(test_res)
}

test_normalite(donnees_ventes$prix_unitaire)

#Question 18. Automatisation graphique et export PNG

boxplot_categorie <- function(var_name) {
  png(file = paste0("boxplot_", var_name, ".png"), width = 800, height = 600)
  par(mfrow = c(2, 2))
  for(r in unique(donnees_ventes$region)) {
    sub_df <- donnees_ventes %>% filter(region == r)
    boxplot(sub_df[[var_name]] ~ sub_df$categorie, main = paste("Région :", r), col = "lavender")
  }
  dev.off()
}

boxplot_categorie("prix_unitaire")

#Question 19. Simulation de Monte-Carlo

mu <- mean(donnees_ventes$prix_unitaire)
sigma <- sd(donnees_ventes$prix_unitaire)

# Simulation de 1000 échantillons de taille 100
simulations <- replicate(1000, mean(rnorm(100, mean = mu, sd = sigma)))

# Intervalle de confiance à 95%
ic_95 <- quantile(simulations, probs = c(0.025, 0.975))
hist(simulations, col = "lightgreen", main = "Distribution de Monte-Carlo")
abline(v = ic_95, col = "red", lwd = 2, lty = 2)

#Question 20. Fonction rapport_client avec gestion des erreurs 

rapport_client <- function(id) {
if(!id %in% donnees_ventes$client_id) {
  stop("Erreur : L'identifiant client spécifié n'existe pas dans la base.")
}

client_data <- donnees_ventes %>% filter(client_id == id)
total_dep <- sum(client_data$ca)
fav <- client_data %>% count(produit) %>% arrange(desc(n)) %>% slice(1) %>% pull(produit)
reg_p <- client_data %>% count(region) %>% arrange(desc(n)) %>% slice(1) %>% pull(region)

cat("--- Résumé Client :", id, "---\n")
cat("Total dépensé :", total_dep, "€\n")
cat("Produit favori :", fav, "\n")
cat("Région principale :", reg_p, "\n")
}
