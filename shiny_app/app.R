# ==============================================================================
# PARTIE 6 : APPLICATION INTERACTIVE SHINY
# ==============================================================================

library(shiny)
library(shinythemes)
library(tidyverse)
library(viridis)
library(plotly)

# 1. Chargement et préparation des données
donnees <- read.csv("ventes.csv", stringsAsFactors = FALSE)
donnees$date <- as.Date(donnees$date)
donnees_ca <- donnees %>% mutate(chiffre_affaires = prix_unitaire * quantite)

# ==============================================================================
# UI : Interface Utilisateur (Le Design)
# ==============================================================================
ui <- fluidPage(
  
  # Thème visuel et Titre principal
  theme = shinythemes::shinytheme("cosmo"), 
  titlePanel("📊 Tableau de Bord Interactif - Analyse des Ventes "),
  
  sidebarLayout(
    # Panneau latéral gauche pour les filtres interactifs
    sidebarPanel(
      h4("Filtres globaux"),
      hr(),
      # Filtre 1 : Sélection de la Région
      selectInput("choix_region", "Choisir une Région :", 
                  choices = c("Toutes les régions", unique(donnees_ca$region)),
                  selected = "Toutes les régions"),
      
      # Filtre 2 : Sélection de la Catégorie de produit
      checkboxGroupInput("choix_categorie", "Catégories de produits :",
                         choices = unique(donnees_ca$categorie),
                         selected = unique(donnees_ca$categorie)),
      
      hr(),
      p("Développé dans le cadre du projet L2 Big Data.", style = "font-size: 11px; color: gray;")
    ),
    
    # Panneau principal à droite avec des Onglets
    mainPanel(
      tabsetPanel(
        # Onglet 1 : Vue d'ensemble et KPI
        tabPanel("📈 Vue d'ensemble", 
                 br(),
                 fluidRow(
                   column(4, wellPanel(style = "background-color: #f7f9fa;", 
                                       h5("Chiffre d'Affaires Total"), 
                                       h3(textOutput("kpi_ca")))),
                   column(4, wellPanel(style = "background-color: #f7f9fa;", 
                                       h5("Nombre de Transactions"), 
                                       h3(textOutput("kpi_transactions")))),
                   column(4, wellPanel(style = "background-color: #f7f9fa;", 
                                       h5("Panier Moyen"), 
                                       h3(textOutput("kpi_panier"))))
                 ),
                 hr(),
                 plotlyOutput("graphe_evolution")
        ),
        
        # Onglet 2 : Analyses détaillées (Boxplot interactif)
        tabPanel("🔍 Analyse des Prix", 
                 br(),
                 plotlyOutput("graphe_boxplot")
        )
      )
    )
  )
)

# ==============================================================================
# SERVER : La Logique (Le Moteur)
# ==============================================================================
server <- function(input, output, session) {
  
  # 1. Créer un jeu de données "réactif" filtré en temps réel
  donnees_filtrees <- reactive({
    df <- donnees_ca
    
    # Filtrage par région si une région spécifique est choisie
    if (input$choix_region != "Toutes les régions") {
      df <- df %>% filter(region == input$choix_region)
    }
    
    # Filtrage par catégorie
    df <- df %>% filter(categorie %in% input$choix_categorie)
    
    return(df)
  })
  
  # 2. Calcul et affichage des indicateurs clés (KPI)
  output$kpi_ca <- renderText({
    paste0(format(round(sum(donnees_filtrees()$chiffre_affaires), 0), big.mark = " "), " €")
  })
  
  output$kpi_transactions <- renderText({
    format(nrow(donnees_filtrees()), big.mark = " ")
  })
  
  output$kpi_panier <- renderText({
    paste0(round(mean(donnees_filtrees()$chiffre_affaires), 2), " €")
  })
  
  # 3. Rendu du graphique d'évolution temporel (Onglet 1)
  output$graphe_evolution <- renderPlotly({
    g <- donnees_filtrees() %>%
      mutate(annee_mois = format(date, "%Y-%m")) %>%
      group_by(annee_mois, categorie) %>%
      summarise(CA = sum(chiffre_affaires), .groups = 'drop') %>%
      ggplot(aes(x = annee_mois, y = CA, fill = categorie)) +
      geom_bar(stat = "identity") +
      scale_fill_viridis_d(option = "viridis") +
      theme_minimal() +
      labs(title = "Évolution du CA par mois et catégorie (Filtré)", x = "Mois", y = "CA (€)") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(g)
  })
  
  # 4. Rendu du boxplot des prix unitaires (Onglet 2)
  output$graphe_boxplot <- renderPlotly({
    g <- ggplot(donnees_filtrees(), aes(x = categorie, y = prix_unitaire, fill = promotion)) +
      geom_boxplot() +
      scale_fill_viridis_d(option = "plasma") +
      theme_light() +
      labs(title = "Distribution des prix unitaires selon la sélection", x = "Catégorie", y = "Prix (€)")
    
    ggplotly(g)
  })
}

# Lancement officiel de l'application
shinyApp(ui = ui, server = server)

