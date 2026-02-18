############################################################
# ui.R — Version finale optimisée
############################################################
library(shiny)
library(bslib)
library(leaflet)
library(DT)
library(shinyjs)

if (!exists("ASSET_UID_DEFAULT")) {
  ASSET_UID_DEFAULT <- "aKYy4QvrW4gY2QLQnH3JVR"
}

ui <- page_navbar(
  title = "📊 Supervision Stratégique",
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2C3E50", 
    base_font = font_google("Inter")
  ),
  
  header = tags$head(
    useShinyjs(),
    tags$style(HTML("
      .navbar { box-shadow: 0 2px 10px rgba(0,0,0,0.1); border-bottom: 1px solid #ddd; }
      .sidebar { background-color: #f8f9fa !important; border-right: 1px solid #eee !important; }
      .card { border-radius: 10px !important; border: none !important; box-shadow: 0 4px 6px rgba(0,0,0,0.05); }
      .value-box { border-radius: 12px !important; box-shadow: 0 4px 15px rgba(0,0,0,0.08); }
      .btn-primary { border-radius: 8px; font-weight: 600; background: linear-gradient(135deg, #2C3E50 0%, #456789 100%); border: none; }
      body { background-color: #f4f7f9; }
    "))
  ),
  
  # PAGE DE LOGIN
  conditionalPanel(
    condition = "output.logged == false",
    div(style = "width: 400px; margin: auto; padding: 20px; margin-top: 100px;",
        card(
          card_header(class = "bg-primary text-white", "🔐 Accès Sécurisé - ANSD"),
          div(style = "padding: 15px;",
              textInput("user_id", "Identifiant (Nom Kobo)", 
                        placeholder = "Ex: Mame Balla Bousso"),
              passwordInput("user_pw", "Mot de passe", value = ""),
              actionButton("login_btn", "Se connecter", 
                           class = "btn-primary w-100", 
                           icon = icon("sign-in-alt"))
          )
        )
    )
  ),
  
  # ========== ONGLET 1 : TABLEAU DE BORD (COMPLET) ==========
  nav_panel(
    title = "📊 Tableau de bord",
    value = "dashboard",
    
    conditionalPanel(
      condition = "output.logged == true",
      
      layout_sidebar(
        sidebar = sidebar(
          width = 300,
          
          card(
            card_header("👤 Profil connecté"),
            div(style = "padding: 10px;", uiOutput("user_info"))
          ),
          
          card(
            card_header("Source de données"),
            textInput("asset_uid", "ASSET UID", value = ASSET_UID_DEFAULT),
            actionButton("refresh", "🚀 Synchroniser Kobo", class = "btn-primary w-100")
          ),
          
          card(
            card_header("Filtres d'analyse"),
            uiOutput("f_region"),
            uiOutput("f_enqueteur"),
            dateRangeInput("f_dates", "Période de collecte", 
                           start = Sys.Date() - 30, 
                           end = Sys.Date())
          )
        ),
        
        # KPIs
        layout_columns(
          fill = FALSE,
          height = "140px",
          value_box(title = "Soumissions", value = textOutput("k_sub"), 
                    showcase = span("📑", style="font-size:2em;"), theme = "primary"),
          value_box(title = "Agents actifs", value = textOutput("k_enq"), 
                    showcase = span("👥", style="font-size:2em;"), theme = "info"),
          value_box(title = "Indice GPS", value = textOutput("k_gps"), 
                    showcase = span("📍", style="font-size:2em;"), theme = "success"),
          value_box(title = "Complétion moyenne", value = textOutput("k_completion"), 
                    showcase = span("📈", style="font-size:2em;"), theme = "warning")
        ),
        
        # GRAPHIQUES : Flux temporel et Horaires
        layout_columns(
          card(
            card_header("📈 Flux temporel de collecte"),
            plotOutput("plot_jour", height = "350px"),
            full_screen = TRUE
          ),
          card(
            card_header("⏰ Horaire d'interview (Détection fraude)"),
            plotOutput("plot_horaire", height = "350px"),
            full_screen = TRUE,
            card_footer("🌙 Zones rouges : Horaires suspects (0h-7h et 19h-24h)")
          )
        )
      )
    )
  ),
  
  # ========== ONGLET 2 : QUALITÉ - DURÉES ==========
  nav_panel(
    title = "⏱️ Qualité des durées",
    value = "durees",
    
    conditionalPanel(
      condition = "output.logged == true",
      card(
        card_header("Distribution des durées d'enquête (Détection questionnaires suspects)"),
        plotOutput("plot_qualite", height = "600px"),
        full_screen = TRUE,
        card_footer("🔴 Trop court (< 5 min) | 🟡 Trop long (> 60 min) | 🟢 Conforme")
      )
    )
  ),
  
  # ========== ONGLET 3 : CARTE GPS ==========
  nav_panel(
    title = "🗺️ Carte GPS",
    value = "carte",
    
    conditionalPanel(
      condition = "output.logged == true",
      layout_sidebar(
        sidebar = sidebar(
          width = 250,
          card(
            helpText("🔵 Points donnant les traces des agents")
          )
        ),
        leafletOutput("map_all", height = "85vh")
      )
    )
  ),
  
  # ========== ONGLET 4 : BASE DE DONNÉES ==========
  nav_panel(
    title = "📋 Données brutes",
    value = "donnees",
    
    conditionalPanel(
      condition = "output.logged == true",
      card(
        card_header("Registre complet des soumissions"),
        DTOutput("tbl_data"),
        full_screen = TRUE
      )
    )
  )
)

 