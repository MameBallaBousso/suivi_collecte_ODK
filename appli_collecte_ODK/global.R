############################################################
# global.R — Connexion Kobo + préparation sécurisée
############################################################

# --- 0. CHARGEMENT DES PACKAGES ---
library(shiny)
library(bslib)
library(bsicons) 
library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(readxl)
library(sf)
library(leaflet)
library(leaflet.extras)
library(DT)
library(lubridate)
library(ggplot2)
library(scales)
library(shinyjs)

# --- PARAMÈTRES DE CONNEXION ---
BASE_URL_DEFAULT <- "https://eu.kobotoolbox.org"
ASSET_UID_DEFAULT <- "aKYy4QvrW4gY2QLQnH3JVR"
KOBO_TOKEN <- "*********"

# --- 1. FONCTIONS DE RÉCUPÉRATION ---

fetch_all_submissions <- function(base_url, asset_uid, token) {
  url <- paste0(base_url, "/api/v2/assets/", asset_uid, "/data/")
  r <- GET(url, add_headers(Authorization = paste("Token", token)))
  if (status_code(r) != 200) {
    stop("Erreur Kobo API. Code: ", status_code(r))
  }
  res <- fromJSON(content(r, "text", encoding = "UTF-8"), simplifyVector = FALSE)
  if (is.null(res$results) || length(res$results) == 0) return(list())
  res$results
}

flatten_main <- function(subs) {
  if (length(subs) == 0) return(tibble())
  map_dfr(subs, function(x) {
    x[!sapply(x, is.list)] |> as_tibble()
  })
}

# --- 2. FONCTIONS DE NETTOYAGE & JOINTURE ---

build_app_ready <- function(main_data) {
  # PROTECTION : Si pas de données, on renvoie un tableau vide
  if (is.null(main_data) || nrow(main_data) == 0) return(tibble())
  
  main <- as.data.frame(main_data)
  
  # Identification des colonnes pour le calcul de complétion
  cols_data <- names(main)[grep("^sec", names(main))]
  if (length(cols_data) == 0) cols_data <- names(main)
  
  df <- main %>%
    mutate(
      # 1. Calculs de base
      nb_remplis = rowSums(!is.na(select(., all_of(cols_data)))),
      t_comp = round((nb_remplis / length(cols_data)) * 100, 1),
      start_time = suppressWarnings(ymd_hms(start)),
      end_time = suppressWarnings(ymd_hms(end)),
      d_min = as.numeric(difftime(end_time, start_time, units = "mins")),
      d_min = ifelse(is.na(d_min) | d_min < 0, 0, d_min),
      
      statut = case_when(
        d_min < 5  ~ "🔴 Trop court",
        d_min > 60 ~ "🟡 Trop long",
        TRUE       ~ "🟢 Conforme"
      )
    ) %>%
    transmute(
      id = `_id`,
      submit_dt = suppressWarnings(ymd_hms(`_submission_time`)),
      jour = as.Date(submit_dt),
      heure = as.numeric(format(submit_dt, "%H")), 
      enqueteur = trimws(as.character(`sec00/id1_enqueteur`)),
      superviseur = trimws(as.character(`sec00/id2_superviseur`)),
      region = as.character(`secA/a01_region`),
      departement = as.character(`secA/a02_departement`),
      commune = as.character(`secA/a03_commune`),
      gps_raw = as.character(`secA/gps_boutique`),
      duree_min = d_min,
      taux_completion = t_comp,
      statut_qualite = statut
    ) %>%
    mutate(
      # 2. Extraction GPS
      lat = suppressWarnings(as.numeric(str_split_fixed(gps_raw, " ", 4)[, 1])),
      lon = suppressWarnings(as.numeric(str_split_fixed(gps_raw, " ", 4)[, 2])),
      gps_statut = if_else(is.na(lat) | is.na(lon), "❌ Erreur GPS", "✅ OK"),
      
      # 3. Marqueur de trace simple (Remplace les doublons)
      alerte_gps = "✅ Trace enregistrée",
      nb_meme_endroit = 1
    ) %>%
    # 4. Tri final par date
    arrange(desc(submit_dt))
  
  return(df)
}

join_admin_names <- function(df) {
  # PROTECTION : C'est ici que l'erreur rouge arrivait. 
  # Si df est vide, on n'essaie même pas de joindre.
  if (is.null(df) || nrow(df) == 0) return(df)
  
  tryCatch({
    if (!dir.exists("tables")) return(df)
    
    com_dep <- read_excel("tables/com_dep.xlsx") %>% mutate(cod_com = str_pad(as.character(cod_com), 8, "left", "0"))
    dep_decoup <- read_excel("tables/dep_decoup.xlsx") %>% mutate(cod_dep = str_pad(as.character(cod_dep), 3, "left", "0"))
    reg_decoup <- read_excel("tables/region_decoup.xlsx") %>% mutate(cod_reg = str_pad(as.character(cod_reg), 2, "left", "0"))
    
    df %>%
      mutate(
        cod_reg = str_pad(as.character(region), 2, "left", "0"),
        cod_dep = str_pad(as.character(departement), 3, "left", "0"),
        cod_com = str_pad(as.character(commune), 8, "left", "0")
      ) %>%
      left_join(reg_decoup %>% select(cod_reg, region_nom = region), by = "cod_reg") %>%
      left_join(dep_decoup %>% select(cod_dep, dep_nom = departement), by = "cod_dep") %>%
      left_join(com_dep %>% select(cod_com, commune_nom = commune), by = "cod_com") %>%
      mutate(
        region_nom = coalesce(region_nom, paste0("REG_", cod_reg)),
        commune_nom = coalesce(commune_nom, paste0("COM_", cod_com))
      )
  }, error = function(e) { df })
}

# --- 3. EXÉCUTION DU CHARGEMENT INITIAL ---
raw_subs <- tryCatch({
  fetch_all_submissions(BASE_URL_DEFAULT, ASSET_UID_DEFAULT, KOBO_TOKEN)
}, error = function(e) { list() })

main_initial <- flatten_main(raw_subs)

# --- 4. GÉNÉRATION DES ACCÈS ---
if (nrow(main_initial) > 0) {
  agents_liste <- unique(trimws(as.character(main_initial$`sec00/id1_enqueteur`)))
  supers_liste <- unique(trimws(as.character(main_initial$`sec00/id2_superviseur`)))
  agents_liste <- agents_liste[!is.na(agents_liste) & agents_liste != ""]
  supers_liste <- supers_liste[!is.na(supers_liste) & supers_liste != ""]
} else {
  agents_liste <- character(0); supers_liste <- character(0)
}

credentials <- data.frame(
  user = c("Admin", agents_liste, supers_liste),
  password = c("secret", rep("ansd2026", length(agents_liste) + length(supers_liste))),
  role = c("admin", rep("enqueteur", length(agents_liste)), rep("superviseur", length(supers_liste))),
  stringsAsFactors = FALSE
)