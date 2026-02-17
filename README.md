# 📊 Supervision Stratégique – Projet Final en logiciel de collecte (Cspro, Survey et ODK) ISE2 (2025-2026)

## 🎯 Objectif du projet

Ce projet a été développé dans le cadre du cours **Logiciels de collecte (CsPro, survey Solution & ODK)**.

L’objectif est de mettre en place un **système complet de collecte et de supervision des données** permettant :

- 📱 La collecte mobile via un des logiciels (ici ODK)
- ☁️ La centralisation sur un serveur (ici Kobo)
- 📊 La supervision stratégique et le contrôle qualité via une application développée en R
- 🚨 La détection d’anomalies potentielles (Tricherie sur la collecte via les horaires, la durée de remplissage,... questionnaires suspects)

Le questionnaire est destiné aux unités économiques opérant dans le commerce afin d’évaluer la **marge de transport (vue de l’acheteur)**.

---
# 👥 Équipe

Projet réalisé par :
- **Mame Balla Bousso**
- **Aissatou Séga Diallo**
- **Albert Paulinah**

# 🏗️ Architecture du système


Enquêteur (ODK Collect)
↓
Serveur KoboToolbox
↓
Application R – Supervision stratégique de la collecte (cotés enquêteur/superviseur/admin)


### 🔹 Niveau 1 : Collecte terrain
- ODK Collect
- Localisation GPS
- Répétitions dynamiques (commandes & produits)
- Contraintes intelligentes

### 🔹 Niveau 2 : Centralisation
- Synchronisation via API Kobo
- Mise à jour dynamique des données collectées

### 🔹 Niveau 3 : Supervision
- Authentification sécurisée
- Rôles différenciés (Enquêteur / Superviseur)
- Dashboard interactif
- Contrôle qualité avancé

---
# 🔐 Authentification & Gestion des rôles

Deux niveaux d’accès :

### 👤 Enquêteur
- Visualisation de ses propres enquêtes
- Indicateurs personnels

### 👨‍💼 Superviseur
- Visualisation des agents sous sa responsabilité
- Comparaison des performances
- Contrôle qualité approfondi

---

# 📊 Fonctionnalités principales

## 1️⃣ Indice GPS
Pourcentage de questionnaires ayant capturé la localisation GPS.

Permet de vérifier la présence effective sur le terrain.

---

## 2️⃣ Complétion moyenne
Taux moyen de remplissage du questionnaire.

Permet d’identifier :
- Les questionnaires partiellement remplis
- Les sections potentiellement ignorées
---

## 3️⃣ Qualité des durées
Classification automatique :

- 🔴 Trop court (< seuil paramétrable)
- 🟡 Trop long (> seuil paramétrable)
- 🟢 Conforme

Permet de détecter les questionnaires suspects.

---

## 4️⃣ Flux temporel de collecte

Visualisation des soumissions par date.

Permet de détecter :
- Pics anormaux
- Inactivité prolongée
---

## 5️⃣ Détection d’horaires suspects
Plages horaires anormales pour une enquête de terrain :

- 0h–7h
- 19h–23h
Ces plages indiquer un potentiel fraude.

---

## 6️⃣ Carte GPS interactive

- Visualisation des points collectés
- Tracé des agents
- Contrôle de couverture géographique

Technologie utilisée : Leaflet + OpenStreetMap

---

## 7️⃣ Registre complet des données

- Tableau dynamique
- Filtres multi-critères
- Export CSV / Excel
- Vérification individuelle des soumissions
---

# 🔄 Synchronisation Kobo

À chaque ouverture de l’application :

- Synchronisation automatique via API
- Récupération des nouvelles soumissions
- Mise à jour instantanée des indicateurs

---

# ⚙️ Paramétrage dynamique

L’application permet de :

- Spécifier dynamiquement l’**ASSET UID**
- Pointer vers n’importe quel questionnaire Kobo
- Modifier les seuils de durée
- Modifier les plages horaires suspectes

---

# 🔗 Liens importants

## 📋 Questionnaire Kobo
👉 [Lien vers le questionnaire Kobo](https://eu.kobotoolbox.org/#/forms/aKYy4QvrW4gY2QLQnH3JVR)

## 🌐 Application de supervision (déployée)
👉 [Lien vers l'application en ligne](https://serigneballabousso.shinyapps.io/appli_collecte_ODK/)
Nb : mot de passe : ansd2026 (pour tout acteur ; agent/superviseur)
Les noms des acteurs sont disponibles sur le fichier Excel "Enquêteur"

---
# 🛠️ Technologies utilisées

- ODK Collect
- KoboToolbox (API REST)
- R (Shiny)

---
# 🚀 Points forts du projet
✔ Architecture complète terrain → serveur → supervision  
✔ Authentification sécurisée  
✔ Séparation des rôles  
✔ Détection comportementale (durée & horaire)  
✔ Indicateurs qualité avancés  
✔ Paramétrage flexible  
✔ Synchronisation dynamique  

---

# 📈 Perspectives d’amélioration
- Score qualité automatique par agent
- Alertes automatiques (agent inactif)
- Analyse en temps réel de la marge de transport
- Historique comparatif multi-enquêtes
---
# 📜 Licence

Projet académique – ISE2 2025-2026
