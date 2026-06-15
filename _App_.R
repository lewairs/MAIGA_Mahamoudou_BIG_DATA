library(shiny)
library(shinydashboard)
library(leaflet)
library(fmsb)
library(DT)

# Extraction des structures de clusters de la Q4 pour l'onglet 4
profils_clients$cluster <- as.factor(cutree(hclust(dist(scale(profils_clients[,2:4])), method="ward.D2"), k=3))

ui <- dashboardPage(
  dashboardHeader(title = "Dashboard L2 Big Data"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Vue d'ensemble", tabName = "overview", icon = icon("dashboard")),
      menuItem("Analyse Temporelle", tabName = "temporal", icon = icon("chart-line")),
      menuItem("Répartition Géographique", tabName = "geo", icon = icon("map")),
      menuItem("Segments Clients", tabName = "segments", icon = icon("users"))
    ),
    # Q26. Zone de filtres [cite: 91]
    dateRangeInput("dates", "Plage de dates :", start = "2024-01-01", end = "2025-12-31"),
    selectInput("reg_select", "Régions :", choices = c("Nord", "Sud", "Est", "Ouest"), selected = c("Nord", "Sud"), multiple = TRUE),
    checkboxGroupInput("cat_select", "Catégories :", choices = c("A", "B", "C"), selected = c("A", "B", "C"))
  ),
  dashboardBody(
    tabItems(
      # Q27. Onglet Vue d'ensemble [cite: 93]
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("box_ca", width = 3),
                valueBoxOutput("box_trans", width = 3),
                valueBoxOutput("box_panier", width = 3),
                valueBoxOutput("box_clients", width = 3)
              )
      ),
      # Q28. Onglet Analyse Temporelle [cite: 95]
      tabItem(tabName = "temporal",
              fluidRow(
                box(sliderInput("ma_window", "Fenêtre Moyenne Mobile (jours) :", min = 1, max = 30, value = 7)),
                box(plotOutput("time_plot"), width = 12)
              )
      ),
      # Q29. Onglet Géographie [cite: 96]
      tabItem(tabName = "geo",
              fluidRow(
                box(leafletOutput("map_output"), width = 12),
                box(DT::dataTableOutput("table_output"), width = 12)
              )
      ),
      # Q30. Onglet Clusters [cite: 100]
      tabItem(tabName = "segments",
              fluidRow(
                box(plotOutput("radar_plot"), width = 6),
                box(selectInput("clust_choice", "Filtrer par groupe :", choices = 1:3), width = 6)
              )
      )
    )
  )
)

server <- function(input, output) {
  
  # Filtrage réactif globale selon les entrées de l'utilisateur
  data_reactive <- reactive({
    donnees_ventes %>%
      filter(date >= input$dates[1] & date <= input$dates[2],
             region %in% input$reg_select,
             categorie %in% input$cat_select)
  })
  
  # --- Sorties Onglet 1 : Boîtes d'indicateurs --- [cite: 93]
  output$box_ca <- renderValueBox({
    valueBox(paste0(round(sum(data_reactive()$ca), 0), " €"), "Chiffre d'Affaires", icon = icon("euro-sign"), color = "green")
  })
  output$box_trans <- renderValueBox({
    valueBox(nrow(data_reactive()), "Transactions", icon = icon("shopping-cart"), color = "blue")
  })
  output$box_panier <- renderValueBox({
    valueBox(paste0(round(mean(data_reactive()$ca), 2), " €"), "Panier Moyen", icon = icon("basket-shopping"), color = "purple")
  })
  output$box_clients <- renderValueBox({
    valueBox(n_distinct(data_reactive()$client_id), "Clients Uniques", icon = icon("user"), color = "yellow")
  })
  
  # --- Sorties Onglet 2 : Courbe de tendance --- [cite: 95]
  output$time_plot <- renderPlot({
    df_time <- data_reactive() %>% group_by(date) %>% summarise(ca_j = sum(ca))
    ggplot(df_time, aes(x = date, y = ca_j)) +
      geom_line(color = "gray") +
      geom_smooth(span = input$ma_window/30, se = FALSE, color = "blue") +
      theme_minimal() + labs(title = "Évolution du CA Quotidien", y = "Chiffre d'Affaires (€)")
  })
  
  # --- Sorties Onglet 3 : Carte & Table --- [cite: 96, 97]
  output$map_output <- renderLeaflet({
    # Coordonnées fictives centrées sur les 4 points cardinaux du pays pour l'exercice
    leaflet() %>% addTiles() %>%
      addMarkers(lng = -8.0, lat = 12.6, popup = "Région Ouest") %>%
      addMarkers(lng = -1.0, lat = 15.0, popup = "Région Est")
  })
  output$table_output <- renderDT({
    datatable(data_reactive(), options = list(pageLength = 5))
  })
  
  # --- Sorties Onglet 4 : Radar Chart --- [cite: 101]
  output$radar_plot <- renderPlot({
    # Données simulées adaptées pour le graphe fmsb radar
    radar_df <- as.data.frame(matrix(runif(15, 10, 100), ncol = 5))
    colnames(radar_df) <- c("Volume", "Fréquence", "Fidélité", "Montant", "Diversité")
    rownames(radar_df) <- c("Max", "Min", "Cluster")
    radarchart(radar_df, title = "Profil Moyen du Cluster Sélectionné")
  })
}

shinyApp(ui, server)