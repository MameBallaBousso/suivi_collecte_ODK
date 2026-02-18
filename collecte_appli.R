############################################################
# Projet de logiciel de collecte
# Extraction, mise à plat et préparation des soumissions KoboToolbox
############################################################

# Packages (à installer si besoin)
# install.packages(c("httr2","jsonlite","dplyr","tidyr","stringr","purrr","httr","tibble"))
library(readxl)
library(httr2)
library(jsonlite)
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(httr)
library(tibble)
library(lubridate)
library(ggplot2)
library(scales)
library(janitor)
library(forcats)

############################################################
# 1) Paramètres de connexion KoboToolbox
############################################################
BASE_URL  <- "https://eu.kobotoolbox.org"
TOKEN <- Sys.getenv("KOBO_TOKEN")
ASSET_UID <- "aKYy4QvrW4gY2QLQnH3JVR"

# Endpoint des données (soumissions)
url <- paste0(BASE_URL, "/api/v2/assets/", ASSET_UID, "/data/")

############################################################
# 2) Requête API : récupération des données brutes
############################################################
r <- GET(
  url,
  add_headers(Authorization = paste("Token", TOKEN))
)

# Contrôle rapide : statut HTTP + aperçu du contenu brut
status_code(r)
cat(content(r, "text", encoding="UTF-8"))

############################################################
# 3) Parsing JSON : liste des soumissions
############################################################
res  <- fromJSON(content(r, "text", encoding = "UTF-8"), simplifyVector = FALSE)
subs <- res$results                # liste de soumissions
length(subs)

############################################################
# 4) Mise à plat : extraction des champs simples (non-list)
############################################################
main <- map_dfr(subs, \(x) {
  x[!sapply(x, is.list)] |> as_tibble()
})

glimpse(main)

############################################################
# 5) GPS : extraction lat/lon/alt/acc si le champ existe
############################################################
if ("secA/gps_boutique" %in% names(main)) {
  main <- main %>%
    mutate(
      gps_raw = .data[["secA/gps_boutique"]],
      lat = as.numeric(str_split_fixed(gps_raw, " ", 4)[,1]),
      lon = as.numeric(str_split_fixed(gps_raw, " ", 4)[,2]),
      alt = as.numeric(str_split_fixed(gps_raw, " ", 4)[,3]),
      acc = as.numeric(str_split_fixed(gps_raw, " ", 4)[,4])
    )
}

############################################################
# 6) Jeu de données "app_ready" : variables utiles pour l’analyse/APP
############################################################
app_ready <- main %>%
  transmute(
    id = `_id`,
    date_soumission = `_submission_time`,
    debut = start,
    fin = end,
    mode_soumission = `_status`,
    compte_kobo = `_submitted_by`,
    appareil = deviceid,
    uuid = `_uuid`,
    
    enqueteur = `sec00/id1_enqueteur`,
    superviseur = `sec00/id2_superviseur`,
    date_entretien = `sec00/id3_date`,
    
    region = `secA/a01_region`,
    departement = `secA/a02_departement`,
    commune = `secA/a03_commune`,
    milieu = `secA/a04_milieu`,
    gps_raw = `secA/gps_boutique`,
    
    transport_facture = `secC/c01_transport_facture`,
    periode = `secC/c01_periode`,
    nb_services = suppressWarnings(as.integer(`secC/n_services_transport`)),
    
    role_repondant = `secA/a09_role`,
    a_ninea = `secA/a10_ninea`,
    nature_entreprise = `secA/a10a_nat_entr`
  )

############################################################
# 7) Variables dérivées : lat/lon + durée d’entretien (minutes)
############################################################
app_ready <- app_ready %>%
  mutate(
    lat = as.numeric(str_split_fixed(gps_raw, " ", 4)[,1]),
    lon = as.numeric(str_split_fixed(gps_raw, " ", 4)[,2]),
    duree_min = as.numeric(difftime(
      as.POSIXct(fin, tz="UTC"),
      as.POSIXct(debut, tz="UTC"),
      units = "mins"
    ))
  )

# Importation des dictionnaires de données sur les noms des régions, départements et communes

com_dep <- read_excel("tables/com_dep.xlsx")
dep_decoup <- read_excel("tables/dep_decoup.xlsx")
region_decoup <- read_excel("tables/region_decoup.xlsx")

# app_ready : codes
app_ready2 <- app_ready %>%
  mutate(
    cod_reg = str_pad(as.character(region), width = 2, side = "left", pad = "0"),
    cod_dep = str_pad(as.character(departement), width = 3, side = "left", pad = "0"),
    cod_com = str_pad(as.character(commune), width = 8, side = "left", pad = "0")
  )

# Joindre les noms Région / Département / Commune
# tables de découpage : codes
region_decoup2 <- region_decoup %>%
  mutate(cod_reg = str_pad(as.character(cod_reg), width = 2, side = "left", pad = "0"))

dep_decoup2 <- dep_decoup %>%
  mutate(
    cod_reg = str_pad(as.character(cod_reg), width = 2, side = "left", pad = "0"),
    cod_dep = str_pad(as.character(cod_dep), width = 3, side = "left", pad = "0")
  )

com_dep2 <- com_dep %>%
  mutate(
    cod_dep = str_pad(as.character(cod_dep), width = 3, side = "left", pad = "0"),
    cod_com = str_pad(as.character(cod_com), width = 8, side = "left", pad = "0")
  )



app_named <- app_ready2 %>%
  left_join(region_decoup2 %>% rename(region_nom = region), by = "cod_reg") %>%
  left_join(dep_decoup2 %>% rename(dep_nom = departement), by = c("cod_reg","cod_dep")) %>%
  left_join(com_dep2 %>% rename(commune_nom = commune), by = c("cod_dep","cod_com")) %>%
  mutate(
    # dates propres
    debut_dt = ymd_hms(debut, tz = "UTC"),
    fin_dt   = ymd_hms(fin, tz = "UTC"),
    submit_dt = ymd_hms(date_soumission, tz = "UTC"),
    jour = as.Date(submit_dt),
    
    # durée (si pas déjà fait)
    duree_min = as.numeric(difftime(fin_dt, debut_dt, units = "mins")),
    
    # sécurité: noms manquants
    region_nom  = if_else(is.na(region_nom), paste0("REG_", cod_reg), region_nom),
    dep_nom     = if_else(is.na(dep_nom), paste0("DEP_", cod_dep), dep_nom),
    commune_nom = if_else(is.na(commune_nom), paste0("COM_", cod_com), commune_nom)
  )


# KPI “Suivi collecte”

kpi <- app_named %>%
  summarise(
    submissions = n(),
    enqueteurs  = n_distinct(enqueteur),
    superviseurs = n_distinct(superviseur),
    jours_couverts = n_distinct(jour),
    duree_moy_min = mean(duree_min, na.rm = TRUE),
    duree_med_min = median(duree_min, na.rm = TRUE),
    pct_gps_ok = mean(!is.na(lat) & !is.na(lon), na.rm = TRUE) * 100
  ) %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))

kpi

# Graph 1 — Nombre de soumissions par enquêteur (top 15)

df_enq <- app_named %>%
  count(enqueteur, sort = TRUE) %>%
  slice_head(n = 15)

ggplot(df_enq, aes(x = fct_reorder(enqueteur, n), y = n)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 15 — Nombre de soumissions par enquêteur",
    subtitle = "Objectif : repérer l’activité (et les écarts) entre enquêteurs",
    x = "Enquêteur", y = "Nombre de soumissions"
  ) +
  scale_y_continuous(breaks = pretty_breaks())

# Nombre de soumissions par superviseur

df_sup <- app_named %>%
  count(superviseur, sort = TRUE)

ggplot(df_sup, aes(x = fct_reorder(superviseur, n), y = n)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Nombre de soumissions par superviseur",
    subtitle = "Objectif : charge et couverture par supervision",
    x = "Superviseur", y = "Nombre de soumissions"
  ) +
  scale_y_continuous(breaks = pretty_breaks())


# Évolution des soumissions par jour

df_jour <- app_named %>%
  count(jour) %>%
  arrange(jour)

ggplot(df_jour, aes(x = jour, y = n)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Évolution des soumissions par jour",
    subtitle = "Objectif : voir le rythme de collecte + jours creux",
    x = "Date", y = "Nombre de soumissions"
  ) +
  scale_y_continuous(breaks = pretty_breaks())

# Durée moyenne des interviews par région / département

df_duree_reg <- app_named %>%
  group_by(region_nom) %>%
  summarise(
    n = n(),
    duree_moy = mean(duree_min, na.rm = TRUE),
    duree_med = median(duree_min, na.rm = TRUE)
  ) %>%
  arrange(desc(duree_moy))

ggplot(df_duree_reg, aes(x = fct_reorder(region_nom, duree_moy), y = duree_moy)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Durée moyenne d’entretien par région",
    subtitle = "Objectif : détecter interviews trop rapides (suspicion) ou trop longues (difficulté)",
    x = "Région", y = "Durée moyenne (minutes)"
  ) +
  scale_y_continuous(breaks = pretty_breaks())


# Qualité — Détection “interviews suspectes” (trop rapides / trop longues)

# On fixe des seuil (exemple entre 45 min et 180 min)

suspects <- app_named %>%
  mutate(flag = case_when(
    duree_min < 45 ~ "Trop court (< 45 min)",
    duree_min > 180 ~ "Trop long (>180 min)",
    TRUE ~ "OK"
  )) %>%
  count(flag) %>%
  mutate(pct = 100 * n / sum(n))

suspects


# Graphiquement 
ggplot(suspects, aes(x = fct_reorder(flag, n), y = n)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Contrôle qualité — Durées suspectes",
    subtitle = "À vérifier manuellement (recontact, cohérence, GPS, etc.)",
    x = "", y = "Nombre"
  )

# Localisation — “GPS OK vs manquant” + points GPS

gps_stat <- app_named %>%
  mutate(gps_ok = !is.na(lat) & !is.na(lon)) %>%
  count(gps_ok) %>%
  mutate(label = if_else(gps_ok, "GPS OK", "GPS manquant/invalid"))

ggplot(gps_stat, aes(x = label, y = n)) +
  geom_col() +
  labs(
    title = "Qualité GPS",
    subtitle = "Objectif : s’assurer que la géolocalisation est bien capturée",
    x = "", y = "Nombre"
  )


library(sf)
library(leaflet)
library(leaflet.extras)
library(dplyr)
library(stringr)

# Préparer les points GPS (sf)

geo <- app_named %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  mutate(
    lat = as.numeric(lat),
    lon = as.numeric(lon)
  )

# convertir en sf (WGS84)
geo_sf <- st_as_sf(geo, coords = c("lon", "lat"), crs = 4326, remove = FALSE)

nrow(geo_sf)

# Carte interactive “Toutes les soumissions” (clusters + popup)

pal_status <- colorFactor(
  palette = c("#2E86AB","#F6AE2D","#F26419","#33658A"),
  domain  = geo_sf$transport_facture
)

leaflet(geo_sf) %>%
  addProviderTiles(providers$OpenStreetMap) %>%
  addCircleMarkers(
    lng = ~lon, lat = ~lat,
    radius = 5,
    color = ~pal_status(transport_facture),
    stroke = TRUE, weight = 1,
    fillOpacity = 0.8,
    popup = ~paste0(
      "<b>Enquêteur:</b> ", enqueteur, "<br>",
      "<b>Superviseur:</b> ", superviseur, "<br>",
      "<b>Région:</b> ", region_nom, "<br>",
      "<b>Département:</b> ", dep_nom, "<br>",
      "<b>Commune:</b> ", commune_nom, "<br>",
      "<b>Transport facturé:</b> ", transport_facture, "<br>",
      "<b>Date:</b> ", jour, "<br>",
      "<b>Durée (min):</b> ", round(duree_min,1)
    ),
    clusterOptions = markerClusterOptions()
  ) %>%
  addLegend(
    position = "bottomright",
    pal = pal_status, values = ~transport_facture,
    title = "Transport facturé"
  )


# Carte “Par enquêteur” (couleur + couches)

pal_enq <- colorFactor(
  palette = "Set2",
  domain  = geo_sf$enqueteur
)

# Carte
leaflet(geo_sf) %>%
  addProviderTiles(providers$CartoDB.Positron) %>%
  addCircleMarkers(
    lng = ~lon, lat = ~lat,
    radius = 5,
    color = ~pal_enq(enqueteur),
    stroke = TRUE, weight = 1,
    fillOpacity = 0.85,
    popup = ~paste0("<b>Enquêteur:</b> ", enqueteur,
                    "<br><b>Région:</b> ", region_nom,
                    "<br><b>Département:</b> ", dep_nom,
                    "<br><b>Date:</b> ", jour),
    clusterOptions = markerClusterOptions()
  ) %>%
  addLegend("bottomright", pal = pal_enq, values = ~enqueteur, title = "Enquêteur")



# Carte “Heatmap” (densité des soumissions)

leaflet(geo_sf) %>%
  addProviderTiles(providers$CartoDB.DarkMatter) %>%
  addHeatmap(
    lng = ~lon, lat = ~lat,
    blur = 20, max = 0.05, radius = 15
  )


# Carte “Nombre de soumissions par point” (si points identiques)

geo_agg <- geo_sf %>%
  st_drop_geometry() %>%
  group_by(lon, lat, region_nom, dep_nom, commune_nom) %>%
  summarise(n = n(), .groups = "drop") %>%
  st_as_sf(coords = c("lon","lat"), crs = 4326, remove = FALSE)

leaflet(geo_agg) %>%
  addProviderTiles(providers$OpenStreetMap) %>%
  addCircleMarkers(
    lng = ~lon, lat = ~lat,
    radius = ~pmax(4, sqrt(n)*3),
    fillOpacity = 0.7,
    popup = ~paste0(
      "<b>Soumissions:</b> ", n, "<br>",
      "<b>Région:</b> ", region_nom, "<br>",
      "<b>Département:</b> ", dep_nom, "<br>",
      "<b>Commune:</b> ", commune_nom
    )
  )



#  Contrôle qualité géo “points hors Sénégal”

outliers <- geo_sf %>%
  filter(lon < -20 | lon > -10 | lat < 12 | lat > 17) %>%
  select(enqueteur, superviseur, jour, lon, lat, region_nom, dep_nom, commune_nom)

outliers
# Carte des points hors sénégal

leaflet(outliers) %>%
  addProviderTiles(providers$OpenStreetMap) %>%
  addCircleMarkers(lng = ~lon, lat = ~lat, radius = 6,
                   popup = ~paste0(enqueteur, " - ", jour,
                                   "<br>", lon, ", ", lat))




