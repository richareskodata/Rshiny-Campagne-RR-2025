# ======================================================
# 📊 APP SHINY : Campagne de vaccination RR & complémentation en vitamine A et albenidazole 2025 - Togo
# ======================================================

# ---- LIBRAIRIES ----
library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(DT)
library(sf)
library(leaflet)
library(broom)
library(scales)

# ---- CHARGEMENT DES DONNÉES ----
MI_menage <- read_rds("data/MI_menage.rds")

# Interface utilisateur (UI)===========
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = tags$div(
      tags$span("CV-RR :TOGO25", style = "font-weight: bold;")
    ),
    # 🔽 Ajout du text avant le logo
    tags$li(
      class = "dropdown",
      tags$div(
        style = "display: flex; align-items: center; height: 50px; margin: 0 140px 0 20px;",
        tags$div(
          style = "font-size: 16px; font-weight: bold; color: white; line-height: 1.2; text-align: center; white-space: nowrap;",
          "CAMPAGNE NATIONALE INTÉGRÉE DE VACCINATION CONTRE LA ROUGEOLE ET LA RUBÉOLE, ET DE SUPPLÉMENTATION EN VITAMINE A"
        )
      )
    ),
    # 🔽 Ajout du logo OMS à droite
    tags$li(
      class = "dropdown",
      tags$img(
        src = "Logo OMS.png",
        height = "46px",
        style = "margin-top:3px; margin-right:35px;"
      )
    ),
    dropdownMenu(
      type = "messages",
      badgeStatus = "primary",
      messageItem(from = "Support", message = "Mise à jour de la version")
    )
   ),

  dashboardSidebar(
    sidebarMenu(id = "tabs",
                menuItem("📊 Vue d'ensemble", tabName = "dashboard", icon = icon("dashboard")),
                dateRangeInput("periode", label = "Période d'analyse",
                               start = Sys.Date() - 10,
                               min = "2025-10-01",
                               max = Sys.Date(),
                               end = Sys.Date(),
                               separator = "=", format = "yyyy-mm-dd",
                               startview = 'year', language = 'fr'),
                selectInput("region", label = "Sélectionnez la région",
                            choices = c("Toutes", "Grand Lomé", "Maritime", "Plateaux",
                                        "Centrale", "Kara", "Savanes"), selected = "Toutes"),
                selectInput("district", label = "Sélectionnez le district",
                            choices = c("Toutes", "Agoè-Nyivé", "Golfe", "Avé",
                                        "Bas-Mono", "Lacs", "Vo", "Yoto", "Zio"), selected = "Toutes"),
                menuItem("Données PEV", tabName = "Vaccination_data",  icon = icon("syringe")
                ),
                menuItem("Documents utiles", icon = icon("book"),
                         menuSubItem("Strategies CV RR", tabName = "Strategies_camp_RR", icon = icon("file-pdf"))
                ),
                menuItem("À propos", tabName = "about", icon = icon("info-circle"))
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
      .skin-blue .main-header .navbar {
        background-color: #00A7E6 !important;
      }
      .skin-blue .main-header .logo {
        background-color: #00A7E6 !important;
      }
      .skin-blue .main-sidebar {
        background-color: #00A7E6 !important;
      }
      .shiny-input-container label {
        font-size:12px;
        font-weight: bold;
      }
      .shiny-input-container .form-control {
        font-size: 10px;
        font-family: 'Arial', sans-serif;
      }
      h3 {
        color: #007BB5;
        font-weight: bold;
      }
    "))
    ),
    
    tabItems(
      tabItem(tabName = "Strategies_camp_RR",
              fluidRow(
                box(
                  title = "Stratégies ciblées et sélectives dans les campagnes de vaccination contre la rougeole et la rubéole : Orientations provisoires",
                  width = 12, solidHeader = TRUE,
                  tags$iframe(style = "width:100%; height:700px;",
                              src = "Stratégies ciblées et sélectives dans les campagnes de vaccination contre la rougeole et la rubéole.pdf")
                )
              )
      )
      
    )
  )
  
)

# Serveur ===================
server <- function(input, output, session) {
  # Liste des districts par région ==============
  districts_par_region <- list(
    "Grand Lomé" = c("Agoè-Nyivé", "Golfe"),
    "Maritime" = c("Avé", "Bas-Mono", "Lacs", "Vo", "Yoto", "Zio"),
    "Plateaux" = c("Agou", "Akébou", "Amou", "Anié", "Danyi", "Est-Mono", "Haho", "Kloto", "Kpélé", "Moyen-Mono", "Ogou", "Wawa"),
    "Centrale" = c("Blitta", "Mô", "Sotouboua", "Tchamba", "Tchaoudjo"),
    "Kara" = c("Assoli", "Bassar", "Binah", "Dankpen", "Doufelgou", "Kéran", "Kozah"),
    "Savanes" = c("Cinkassé", "Kpendjal", "Kpendjal-Ouest", "Oti", "Oti-Sud", "Tandjoaré", "Tône"),
    "Toutes" = c("Toutes", "Agoè-Nyivé", "Golfe", "Avé", "Bas-Mono", "Lacs", "Vo", "Yoto", "Zio",
                 "Agou", "Akébou", "Amou", "Anié", "Danyi", "Est-Mono", "Haho", "Kloto",
                 "Kpélé", "Moyen-Mono", "Ogou", "Wawa", "Blitta", "Mô", "Sotouboua", "Tchamba",
                 "Tchaoudjo", "Assoli", "Bassar", "Binah", "Dankpen", "Doufelgou", "Kéran", "Kozah",
                 "Cinkassé", "Kpendjal", "Kpendjal-Ouest", "Oti", "Oti-Sud", "Tandjoaré", "Tône")
  )
  # Observer pour la sélection de la région ------
  observe({
    # Vérifiez si la région a été sélectionnée
    req(input$region) # Si rien n'est sélectionné, attend la sélection
    
    region_choisie <- input$region  # Récupérer la région choisie
    
    # Met à jour la liste des districts en fonction de la région choisie
    updateSelectInput(session, "district",
                      choices = c("Toutes", districts_par_region[[region_choisie]]),
                      selected = "Toutes")
  })
}

# Lancer l'application =================
shinyApp(ui = ui, server = server)