############################################################
# server.R — Logique avec conditionalPanel (VERSION COMPLÈTE)
############################################################
server <- function(input, output, session) {
  
  # --- 1. INITIALISATION & VARIABLES RÉACTIVES ---
  data_raw <- reactiveVal(df_global)
  auth <- reactiveValues(logged = FALSE, role = NULL, name = NULL)
  
  # Output pour conditionalPanel (CRITIQUE !)
  output$logged <- reactive({ auth$logged })
  outputOptions(output, "logged", suspendWhenHidden = FALSE)
  
  # --- 2. LOGIQUE DE CONNEXION ---
  observeEvent(input$login_btn, {
    req(input$user_id, input$user_pw)
    
    # Vérification credentials
    user_match <- credentials[credentials$user == input$user_id & 
                                credentials$password == input$user_pw, ]
    
    if (nrow(user_match) == 1) {
      auth$logged <- TRUE
      auth$role <- user_match$role
      auth$name <- user_match$user
      
      showNotification(paste("✅ Bienvenue,", auth$name), 
                       type = "message", duration = 3)
    } else {
      showNotification("❌ Identifiant ou mot de passe incorrect", 
                       type = "error", duration = 5)
    }
  })
  
  
  # --- 2.5. AFFICHAGE DU PROFIL UTILISATEUR ---
  output$user_info <- renderUI({
    req(auth$logged)
    
    role_badge <- switch(auth$role,
                         "admin" = tags$span(class = "badge bg-danger", "Administrateur"),
                         "superviseur" = tags$span(class = "badge bg-warning", "Superviseur"),
                         "enqueteur" = tags$span(class = "badge bg-info", "Enquêteur"),
                         tags$span(class = "badge bg-secondary", auth$role)
    )
    
    tagList(
      tags$p(tags$strong("Nom : "), auth$name),
      tags$p(tags$strong("Rôle : "), role_badge),
      tags$hr(),
      tags$small(
        if (auth$role == "enqueteur") {
          "Vous ne voyez que VOS soumissions"
        } else if (auth$role == "superviseur") {
          "Vous voyez les soumissions de votre équipe"
        } else {
          "Vous avez accès à toutes les données"
        }
      )
    )
  })

  
  # --- 3. SYNCHRONISATION API KOBO ---
  observeEvent(input$refresh, {
    req(auth$logged)
    req(input$asset_uid)
    
    withProgress(message = '🔄 Accès au serveur Kobo...', value = 0, {
      tryCatch({
        incProgress(0.3, detail = "Récupération des soumissions...")
        raw <- fetch_all_submissions(BASE_URL_DEFAULT, input$asset_uid, KOBO_TOKEN)
        
        if (length(raw) == 0) {
          showNotification("⚠️ Aucune soumission trouvée", type = "warning", duration = 5)
          return()
        }
        
        incProgress(0.6, detail = "Nettoyage et calcul qualité...")
        df <- flatten_main(raw) %>% 
          build_app_ready() %>% 
          join_admin_names()
        
        if (nrow(df) == 0) {
          showNotification("⚠️ Données vides après traitement", type = "warning", duration = 5)
          return()
        }
        
        df <- df %>%
          mutate(
            statut_qualite = case_when(
              duree_min < 5 ~ "🔴 Trop court",
              duree_min > 60 ~ "🟡 Trop long",
              TRUE ~ "🟢 Conforme"
            ),
            gps_statut = if_else(is.na(lat) | is.na(lon), "❌ Erreur GPS", "✅ OK")
          )
        
        data_raw(df)
        
        if (nrow(df) > 0 && !all(is.na(df$jour))) {
          updateDateRangeInput(session, "f_dates", 
                               start = min(df$jour, na.rm = TRUE), 
                               end = max(df$jour, na.rm = TRUE))
        }
        
        showNotification(paste("✅", nrow(df), "soumissions synchronisées"), 
                         type = "message", duration = 3)
        
      }, error = function(e) {
        showNotification(paste("❌ Erreur Kobo API:", e$message), 
                         type = "error", duration = 10)
      })
    })
  })
  
  # --- 4. SÉCURITÉ : FILTRAGE PAR RÔLE ---
  df_auth <- reactive({
    req(auth$logged)
    
    # Utiliser les données globales ou data_raw
    res <- if (is.null(data_raw()) || nrow(data_raw()) == 0) {
      df_global
    } else {
      data_raw()
    }
    
    if (nrow(res) == 0) return(tibble())
    
    # Normaliser les espaces
    res <- res %>%
      mutate(
        enqueteur = trimws(as.character(enqueteur)),
        superviseur = trimws(as.character(superviseur))
      )
    
    user_name <- trimws(as.character(auth$name))
    
    # DEBUG
    cat("\n=== DEBUG df_auth ===\n")
    cat("Lignes totales:", nrow(res), "\n")
    cat("Rôle:", auth$role, "\n")
    cat("Nom:", user_name, "\n")
    
    # Filtrage par rôle
    if (auth$role == "enqueteur") {
      res <- res %>% filter(enqueteur == user_name)
      cat("Après filtre enquêteur:", nrow(res), "lignes\n")
    } else if (auth$role == "superviseur") {
      res <- res %>% filter(superviseur == user_name)
      cat("Après filtre superviseur:", nrow(res), "lignes\n")
    }
    
    return(res)
  })
  
  # --- 5. FILTRES DYNAMIQUES ---
  output$f_region <- renderUI({
    req(df_auth())
    
    regions <- unique(df_auth()$region_nom)
    regions <- regions[!is.na(regions)]
    
    selectInput("region_sel", "Région cible", 
                choices = c("Toutes" = "", sort(regions)),
                selected = "")
  })
  
  output$f_enqueteur <- renderUI({
    req(df_auth())
    
    enqueteurs <- unique(df_auth()$enqueteur)
    enqueteurs <- enqueteurs[!is.na(enqueteurs) & enqueteurs != ""]
    
    selectInput("enq_sel", "Agent de terrain", 
                choices = c("Tous" = "", sort(enqueteurs)),
                selected = "")
  })
  
  # --- 6. DONNÉES FILTRÉES ---
  df_filt <- reactive({
    req(df_auth())
    df <- df_auth()
    
    if (nrow(df) == 0) return(df)
    
    # Filtre région
    if (!is.null(input$region_sel) && nzchar(input$region_sel)) {
      df <- df %>% filter(region_nom == input$region_sel)
    }
    
    # Filtre enquêteur
    if (!is.null(input$enq_sel) && nzchar(input$enq_sel)) {
      df <- df %>% filter(enqueteur == input$enq_sel)
    }
    
    # Filtre dates
    if (!is.null(input$f_dates) && length(input$f_dates) == 2) {
      df <- df %>% filter(jour >= input$f_dates[1] & jour <= input$f_dates[2])
    }
    
    cat("DEBUG df_filt:", nrow(df), "lignes après filtres\n")
    return(df)
  })
  
  # --- 7. KPIs ---
  output$k_sub <- renderText({ 
    req(nrow(df_filt()) > 0)
    format(nrow(df_filt()), big.mark = " ") 
  })
  
  output$k_enq <- renderText({ 
    req(nrow(df_filt()) > 0)
    as.character(n_distinct(df_filt()$enqueteur, na.rm = TRUE))
  })
  
  output$k_gps <- renderText({ 
    req(nrow(df_filt()) > 0)
    if (!"gps_statut" %in% names(df_filt())) return("N/A")
    n_ok <- sum(df_filt()$gps_statut == "✅ OK", na.rm = TRUE)
    paste0(round((n_ok / nrow(df_filt())) * 100), "%")
  })
  
  output$k_completion <- renderText({
    req(nrow(df_filt()) > 0)
    paste0(round(mean(df_filt()$taux_completion, na.rm = TRUE), 1), "%")
  })
  
  # --- 8. GRAPHIQUES ---
  output$plot_jour <- renderPlot({
    req(nrow(df_filt()) > 0)
    
    df_filt() %>%
      filter(!is.na(jour)) %>%
      count(jour) %>%
      ggplot(aes(x = jour, y = n)) +
      geom_area(fill = "#2C3E50", alpha = 0.2) +
      geom_line(color = "#2C3E50", linewidth = 1.2) +
      geom_point(color = "#18BC9C", size = 4, stroke = 2, shape = 21, fill = "white") +
      theme_minimal(base_size = 14) +
      theme(
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold")
      ) +
      labs(x = NULL, y = "Volume d'enquêtes")
  })
  
  output$plot_qualite <- renderPlot({
    req(nrow(df_filt()) > 0)
    
    df_filt() %>%
      count(statut_qualite) %>%
      ggplot(aes(x = reorder(statut_qualite, -n), y = n, fill = statut_qualite)) +
      geom_col(width = 0.6) +
      geom_text(aes(label = n), vjust = -0.5, fontface = "bold", size = 5) +
      scale_fill_manual(values = c(
        "🔴 Trop court" = "#E74C3C", 
        "🟡 Trop long" = "#F39C12", 
        "🟢 Conforme" = "#27AE60"
      )) +
      theme_minimal(base_size = 14) +
      theme(
        legend.position = "none",
        panel.grid.major.x = element_blank(),
        axis.text.x = element_text(face = "bold")
      ) +
      labs(x = NULL, y = "Nombre de formulaires")
  })
  
  output$plot_horaire <- renderPlot({
    req(nrow(df_filt()) > 0)
    
    df_filt() %>%
      filter(!is.na(heure)) %>%
      ggplot(aes(x = heure)) +
      geom_histogram(binwidth = 1, fill = "#3498DB", color = "white", linewidth = 0.5) +
      scale_x_continuous(breaks = seq(0, 23, 2), limits = c(-0.5, 23.5)) +
      theme_minimal(base_size = 14) +
      theme(panel.grid.minor = element_blank()) +
      labs(x = "Heure de la journée (0-23h)", y = "Nombre d'enquêtes") +
      annotate("rect", xmin = -0.5, xmax = 7, ymin = 0, ymax = Inf, 
               alpha = 0.1, fill = "red") +
      annotate("rect", xmin = 19, xmax = 23.5, ymin = 0, ymax = Inf, 
               alpha = 0.1, fill = "red") +
      annotate("text", x = 3.5, y = Inf, label = "🌙 Nuit", 
               vjust = 1.5, color = "red", fontface = "bold") +
      annotate("text", x = 21, y = Inf, label = "🌙 Nuit", 
               vjust = 1.5, color = "red", fontface = "bold")
  })
  
  # --- 9. CARTE LEAFLET ---
  output$map_all <- renderLeaflet({
    # 1. Vérification des données
    req(nrow(df_filt()) > 0)
    
    # Filtrer les points qui ont des coordonnées GPS
    df <- df_filt() %>% filter(!is.na(lat) & !is.na(lon))
    
    # Si aucun point GPS n'est trouvé
    if (nrow(df) == 0) {
      return(
        leaflet() %>%
          addProviderTiles(providers$CartoDB.Positron) %>%
          setView(lng = -14.4, lat = 14.7, zoom = 7) %>%
          addControl("<b>Aucune coordonnée GPS disponible</b>", position = "topright")
      )
    }
    
    # 2. Création de la carte (Traces simples)
    leaflet(df) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addCircleMarkers(
        lng = ~lon, lat = ~lat,
        # On utilise une couleur fixe (Bleu) car les doublons n'existent plus
        fillColor = "#2980B9", 
        color = "white", 
        weight = 1, 
        fillOpacity = 0.7, 
        radius = 7,
        # Option de regroupement (clustering)
        clusterOptions = if(isTRUE(input$cluster)) markerClusterOptions() else NULL,
        # Popup mis à jour sans la mention "Doublon"
        popup = ~paste0(
          "<b>📍 Point de collecte</b><br>",
          "<hr style='margin:5px 0;'>",
          "<b>Agent :</b> ", enqueteur, "<br>",
          "<b>Date :</b> ", jour, "<br>",
          "<b>Heure :</b> ", heure, "h<br>",
          "<b>Durée :</b> ", round(duree_min, 1), " min"
        )
      ) %>%
      # On ajoute une légende simple pour le statut GPS
      addLegend("bottomright", 
                colors = "#2980B9", 
                labels = "Position enregistrée", 
                title = "Traces GPS", 
                opacity = 0.8)
  })
  
  # --- 10. TABLE DE DONNÉES ---
  output$tbl_data <- renderDT({
    req(nrow(df_filt()) > 0)
    
    datatable(
      df_filt() %>% 
        select(
          ID = id,
          Date = jour, 
          Enquêteur = enqueteur, 
          Région = region_nom, 
          `Durée (min)` = duree_min,
          `Qualité` = statut_qualite, 
          GPS = gps_statut,
          `Alerte GPS` = alerte_gps
        ),
      extensions = 'Buttons',
      options = list(
        dom = 'Bfrtip', 
        buttons = list(
          'copy',
          list(extend = 'csv', filename = paste0('export_kobo_', Sys.Date())),
          list(extend = 'excel', filename = paste0('export_kobo_', Sys.Date()))
        ),
        pageLength = 25,
        scrollX = TRUE,
        language = list(
          search = "Rechercher:",
          lengthMenu = "Afficher _MENU_ lignes",
          info = "Affichage de _START_ à _END_ sur _TOTAL_ entrées"
        )
      ),
      filter = 'top',
      rownames = FALSE
    ) %>%
      formatStyle('Qualité',
                  backgroundColor = styleEqual(
                    c('🔴 Trop court', '🟡 Trop long', '🟢 Conforme'),
                    c('#ffcccc', '#fff4cc', '#ccffcc')
                  ))
  })
}