
# ==========================================
# PROJET : SERIES CHRONOLOGIQUES
# Dataset : Metro Interstate Traffic Volume
# ETAPE 1 : Chargement des données
# ==========================================

data <- read.csv(
  "data/raw/Metro_Interstate_Traffic_Volume.csv",
  stringsAsFactors = FALSE
)

# Afficher les premières observations
head(data)

# Afficher les dimensions du dataset
dim(data)

# Afficher la structure des variables
str(data)


# Conversion de date_time en format date-heure

data$date_time <- as.POSIXct(
  data$date_time,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "America/Chicago"
)

# Vérification du type
class(data$date_time)

# Affichage des premières dates
head(data$date_time)

# Vérification de la plage temporelle
range(data$date_time)

write.csv(data, "Metro_Traffic_Prepared.csv", row.names = FALSE)
save(data, file = "Metro_Traffic_Prepared.RData")



# ==========================================
# ETAPE 2 : DETECTION DES DOUBLONS
# ==========================================

# Nombre de lignes en double (sans compter la première occurrence)
nb_doublons <- sum(duplicated(data$date_time))

# Nombre d'horodatages distincts concernés par les doublons
nb_dates_dupliquees <- length(unique(
  data$date_time[duplicated(data$date_time)]
))


# Afficher les résultats
cat("Nombre de lignes dupliquees :", nb_doublons, "\n")
cat("Nombre d'horodatages dupliques :", nb_dates_dupliquees, "\n")

# Afficher les observations ayant des horodatages répétés
doublons <- data[
  duplicated(data$date_time) |
    duplicated(data$date_time, fromLast = TRUE),
]

# Afficher les 10 premières observations
head(doublons, 10)

# Suppression des horodatages en double
data <- data[!duplicated(data$date_time), ]

# Vérification du nombre de lignes restantes
nrow(data)

# Vérification des doublons restants
sum(duplicated(data$date_time))

# Vérifier les différences de traffic_volume
trafic_doublons <- aggregate(
  traffic_volume ~ date_time,
  data = doublons,
  FUN = function(x) length(unique(x))
)

# Nombre d'horodatages ayant plusieurs valeurs de trafic
sum(trafic_doublons$traffic_volume > 1)

# Afficher les éventuels cas différents
head(trafic_doublons[trafic_doublons$traffic_volume > 1, ])


# ==========================================
# ETAPE 3 : DETECTION DE LA GRANDE INTERRUPTION
# ==========================================

# 1. Trier les observations par date
data <- data[order(data$date_time), ]

# 2. Calculer les ecarts entre deux observations consecutives
ecarts <- diff(data$date_time)

# 3. Construire un tableau des interruptions
interruptions <- data.frame(
  derniere_date = data$date_time[-nrow(data)],
  date_suivante = data$date_time[-1],
  ecart_heures = as.numeric(ecarts, units = "hours")
)
interruptions

# 4. Identifier les interruptions superieures a 24 heures
grandes_interruptions <- interruptions[
  interruptions$ecart_heures > 24, ]

# 5. Afficher les interruptions detectees
print(grandes_interruptions)

# 6. Afficher les 10 plus grands ecarts
head(
  interruptions[order(-interruptions$ecart_heures), ],
  10
)


# ==========================================
# CONSERVATION DE LA PERIODE APRES INTERRUPTION
# ==========================================

# Date de debut de la periode a conserver
date_debut <- as.POSIXct(
  "2015-06-11 20:00:00",
  tz = "America/Chicago"
)

# Conserver les observations apres l'interruption
data <- data[data$date_time >= date_debut, ]

# Verifier les dimensions
dim(data)

# Verifier la periode conservee
range(data$date_time)

# Afficher les premieres observations
head(data)

# Afficher les dernieres observations
tail(data)

# Trier les données par date
data <- data[order(data$date_time), ]

# Calculer les écarts entre observations successives
ecarts <- diff(data$date_time)

# Identifier les écarts supérieurs à 24 heures
interruptions_restantes <- data.frame(
  derniere_date = data$date_time[-nrow(data)],
  date_suivante = data$date_time[-1],
  ecart_heures = as.numeric(ecarts, units = "hours")
)

interruptions_restantes <- interruptions_restantes[
  interruptions_restantes$ecart_heures > 24,
]

# Afficher les interruptions restantes
print(interruptions_restantes)


# Créer une variable représentant le jour
data$jour <- format(
  data$date_time,
  format = "%Y-%m-%d",
  tz = "America/Chicago"
)

# Compter le nombre d'observations par jour
heures_par_jour <- as.data.frame(
  table(data$jour)
)

# Renommer les colonnes
names(heures_par_jour) <- c("jour", "nb_heures")

# Afficher les statistiques générales
summary(heures_par_jour$nb_heures)

# Afficher les journées ayant moins de 24 observations
jours_incomplets <- heures_par_jour[
  heures_par_jour$nb_heures < 24,
]

print(jours_incomplets)

# Afficher les journées ayant plus de 24 observations
jours_plus_24 <- heures_par_jour[
  heures_par_jour$nb_heures > 24,
]

print(jours_plus_24)


# Examiner les heures disponibles pour quelques journées
dates_a_examiner <- c(
  "2015-10-27",
  "2015-11-15",
  "2016-01-15",
  "2018-08-07"
)

for (d in dates_a_examiner) {
  cat("\nDate :", d, "\n")
  heures <- data$date_time[data$jour == d]
  print(format(heures, "%H:%M"))
}

# Répartition globale des observations selon l'heure
table(format(data$date_time, "%H"))

# Vérifier les jours totalement absents
calendrier <- seq.Date(
  as.Date(min(data$jour)),
  as.Date(max(data$jour)),
  by = "day"
)

jours_absents <- setdiff(
  as.character(calendrier),
  unique(data$jour)
)

length(jours_absents)
head(jours_absents, 20)

# Répartition du nombre d'observations par jour
table(heures_par_jour$nb_heures)

# Nombre de journées selon leur niveau de complétude
cat("Journées avec 24 observations :",
    sum(heures_par_jour$nb_heures == 24), "\n")

cat("Journées avec au moins 18 observations :",
    sum(heures_par_jour$nb_heures >= 18), "\n")

cat("Journées avec moins de 18 observations :",
    sum(heures_par_jour$nb_heures < 18), "\n")

cat("Nombre total de journées :",
    nrow(heures_par_jour), "\n")
# Journées ayant moins de 12 observations
jours_a_exclure <- heures_par_jour[
  heures_par_jour$nb_heures < 12,
]

# Journées conservées
jours_a_conserver <- heures_par_jour[
  heures_par_jour$nb_heures >= 12,
]

cat("Journées à exclure :",
    nrow(jours_a_exclure), "\n")

cat("Journées à conserver :",
    nrow(jours_a_conserver), "\n")

# Sauvegarder une copie des données actuelles
data_avant_filtrage <- data

# Conserver les journées ayant au moins 12 observations
data <- data[
  data$jour %in% jours_a_conserver$jour,
]

# Vérifier le résultat
dim(data)

# Vérifier le nombre de journées restantes
length(unique(data$jour))

# Vérifier le nombre minimal d'heures par jour
summary(table(data$jour))

# Recompter les observations par jour après filtrage
heures_par_jour_final <- table(data$jour)

# Vérifier le nombre minimum et maximum d'heures
summary(as.numeric(heures_par_jour_final))

# Vérifier qu'aucune journée conservée n'a moins de 12 heures
sum(heures_par_jour_final < 12)


# Vérifier le fuseau horaire
attr(data$date_time, "tzone")

# Vérifier le type de date
class(data$date_time)

# Vérifier que les données sont triées
data <- data[order(data$date_time), ]

# Vérifier les premières et dernières dates
range(data$date_time)

# Vérifier les doublons
sum(duplicated(data$date_time))

# Vérifier les heures présentes
sort(unique(format(data$date_time, "%H")))

# Afficher les journées ayant 23 ou 25 observations
jours_23 <- heures_par_jour_final[
  heures_par_jour_final == 23
]

jours_25 <- heures_par_jour_final[
  heures_par_jour_final == 25
]

length(jours_23)
length(jours_25)

# Identifier les journées ayant 23 observations
jours_23_df <- data.frame(
  jour = names(heures_par_jour_final[
    heures_par_jour_final == 23
  ])
)

# Afficher les 20 premières journées
head(jours_23_df, 20)

# Examiner les heures disponibles pour ces journées
for (d in head(jours_23_df$jour, 10)) {
  cat("\nDate :", d, "\n")
  heures <- data$date_time[data$jour == d]
  print(format(heures, "%H:%M %Z"))
}

dates_dst <- c(
  "2015-11-01",
  "2016-03-13",
  "2016-11-06",
  "2017-03-12",
  "2017-11-05",
  "2018-03-11"
)

for (d in dates_dst) {
  cat("\nDate :", d, "\n")
  heures <- data$date_time[data$jour == d]
  print(format(heures, "%Y-%m-%d %H:%M %Z"))
  cat("Nombre d'observations :", length(heures), "\n")
}
dates_test <- c(
  "2017-03-12",
  "2018-03-11"
)

for (d in dates_test) {
  cat("\nDate :", d, "\n")
  
  heures <- sort(data$date_time[data$jour == d])
  
  print(data.frame(
    heure = format(heures, "%H:%M %Z"),
    ecart_avec_precedente = c(
      NA,
      as.numeric(diff(heures), units = "hours")
    )
  ))
}

# Construire l'index horaire régulier
index_horaire <- seq(
  from = min(data$date_time),
  to = max(data$date_time),
  by = "hour"
)

# Vérifier sa longueur
length(index_horaire)

# Vérifier les premières et dernières dates
head(index_horaire)
tail(index_horaire)

# Vérifier les intervalles
summary(as.numeric(diff(index_horaire), units = "hours"))

# Identifier les heures absentes des données
heures_manquantes <- setdiff(
  index_horaire,
  data$date_time
)

# Nombre total d'heures manquantes
length(heures_manquantes)

# Afficher les 20 premières heures manquantes
head(heures_manquantes, 20)

# Vérifier le nombre d'heures réellement présentes
length(unique(data$date_time))

# Vérifier que les deux nombres correspondent
length(index_horaire) -
  length(unique(data$date_time))

# Convertir les dates des heures manquantes en jours
jours_heures_manquantes <- format(
  heures_manquantes,
  "%Y-%m-%d",
  tz = "America/Chicago"
)

# Compter les heures manquantes par jour
nb_heures_manquantes_jour <- as.data.frame(
  table(jours_heures_manquantes)
)

names(nb_heures_manquantes_jour) <- c(
  "jour",
  "nb_heures_manquantes"
)

# Identifier les heures appartenant aux jours exclus
heures_jours_exclus <- sum(
  nb_heures_manquantes_jour$jour %in% jours_a_exclure$jour
)

# Nombre d'heures manquantes sur les jours conservés
heures_jours_conserves <- sum(
  nb_heures_manquantes_jour$nb_heures_manquantes[
    !nb_heures_manquantes_jour$jour %in% jours_a_exclure$jour
  ]
)

cat("Heures absentes sur les jours exclus :", heures_jours_exclus, "\n")
cat("Heures absentes sur les jours conservés :", heures_jours_conserves, "\n")

# Nombre réel d'heures manquantes sur les jours exclus
heures_jours_exclus <- sum(
  nb_heures_manquantes_jour$nb_heures_manquantes[
    nb_heures_manquantes_jour$jour %in% jours_a_exclure$jour
  ]
)

# Vérifier la répartition
cat("Heures absentes sur les jours exclus :",
    heures_jours_exclus, "\n")

cat("Heures absentes sur les jours conservés :",
    heures_jours_conserves, "\n")

cat("Total des heures absentes :",
    heures_jours_exclus + heures_jours_conserves, "\n")

# Garder uniquement les jours conservés
manquantes_jours_conserves <- nb_heures_manquantes_jour[
  !nb_heures_manquantes_jour$jour %in% jours_a_exclure$jour,
]

# Résumé du nombre d'heures manquantes par jour
summary(manquantes_jours_conserves$nb_heures_manquantes)

# Afficher les 20 jours ayant le plus d'heures manquantes
manquantes_jours_conserves <- manquantes_jours_conserves[
  order(-manquantes_jours_conserves$nb_heures_manquantes),
]

head(manquantes_jours_conserves, 20)

# Garder uniquement les heures manquantes
# appartenant aux journées effectivement conservées
manquantes_jours_conserves <- nb_heures_manquantes_jour[
  nb_heures_manquantes_jour$jour %in% jours_a_conserver$jour,
]

# Calculer le nombre réel d'heures à imputer
total_heures_a_imputer <- sum(
  manquantes_jours_conserves$nb_heures_manquantes
)

# Vérifier le résultat
cat("Nombre d'heures à imputer :",
    total_heures_a_imputer, "\n")

cat("Nombre de journées concernées :",
    nrow(manquantes_jours_conserves), "\n")

# Afficher les journées ayant le plus d'heures manquantes
manquantes_jours_conserves <- manquantes_jours_conserves[
  order(-manquantes_jours_conserves$nb_heures_manquantes),
]

head(manquantes_jours_conserves, 20)

# Préparer les variables de référence
data$jour_semaine <- format(
  data$date_time,
  "%u",
  tz = "America/Chicago"
)

data$heure <- format(
  data$date_time,
  "%H",
  tz = "America/Chicago"
)

# Créer une clé jour de semaine + heure
data$cle_imputation <- paste(
  data$jour_semaine,
  data$heure,
  sep = "_"
)

# Préparer les heures à imputer
heures_a_imputer <- index_horaire[
  format(index_horaire, "%Y-%m-%d",
         tz = "America/Chicago") %in% jours_a_conserver$jour
]

heures_a_imputer <- setdiff(
  heures_a_imputer,
  data$date_time
)

# Construire les clés des heures manquantes
jour_semaine_manquant <- format(
  heures_a_imputer,
  "%u",
  tz = "America/Chicago"
)

heure_manquante <- format(
  heures_a_imputer,
  "%H",
  tz = "America/Chicago"
)

cles_manquantes <- paste(
  jour_semaine_manquant,
  heure_manquante,
  sep = "_"
)

# Vérifier les références disponibles
cles_disponibles <- unique(data$cle_imputation)

cat("Heures à imputer :", length(heures_a_imputer), "\n")

cat("Heures avec référence disponible :",
    sum(cles_manquantes %in% cles_disponibles), "\n")

cat("Heures sans référence disponible :",
    sum(!cles_manquantes %in% cles_disponibles), "\n")
# Calculer la moyenne du trafic par jour de semaine et par heure
moyennes_reference <- aggregate(
  traffic_volume ~ cle_imputation,
  data = data,
  FUN = mean
)

# Renommer la colonne de moyenne
names(moyennes_reference)[2] <- "trafic_moyen"

# Vérifier le nombre de références
nrow(moyennes_reference)

# Afficher quelques références
head(moyennes_reference, 15)

# Vérifier l'absence de moyennes manquantes
sum(is.na(moyennes_reference$trafic_moyen))

# Compter les observations utilisées pour chaque référence
effectifs_reference <- aggregate(
  traffic_volume ~ cle_imputation,
  data = data,
  FUN = length
)

names(effectifs_reference)[2] <- "nb_observations"

# Résumé des effectifs
summary(effectifs_reference$nb_observations)

# Plus petites tailles d'échantillon
effectifs_reference <- effectifs_reference[
  order(effectifs_reference$nb_observations),
]

head(effectifs_reference, 15)

# Plus grandes tailles d'échantillon
tail(effectifs_reference, 10)
# Vérifier les valeurs manquantes originales
sum(is.na(data$traffic_volume))
# Construire l'index horaire des journées conservées
index_jours_conserves <- index_horaire[
  format(
    index_horaire,
    "%Y-%m-%d",
    tz = "America/Chicago"
  ) %in% jours_a_conserver$jour
]

# Vérifier le nombre d'heures
length(index_jours_conserves)
# Identifier les heures absentes des données
heures_a_imputer <- setdiff(
  index_jours_conserves,
  data$date_time
)

# Nombre total d'heures manquantes
length(heures_a_imputer)
# Réorganiser les données selon l'index horaire
data_complete <- data[
  match(index_jours_conserves, data$date_time),
]

# Réattribuer les dates horaires complètes
data_complete$date_time <- index_jours_conserves

# Identifier les observations ajoutées
data_complete$trafic_impute <- is.na(
  data_complete$traffic_volume
)
# Identifier le jour de la semaine
data_complete$jour_semaine <- format(
  data_complete$date_time,
  "%u",
  tz = "America/Chicago"
)

# Identifier l'heure
data_complete$heure <- format(
  data_complete$date_time,
  "%H",
  tz = "America/Chicago"
)

# Construire la clé d'imputation
data_complete$cle_imputation <- paste(
  data_complete$jour_semaine,
  data_complete$heure,
  sep = "_"
)
# Associer les moyennes aux observations
indice_reference <- match(
  data_complete$cle_imputation,
  moyennes_reference$cle_imputation
)

# Récupérer les moyennes correspondantes
trafic_estime <- moyennes_reference$trafic_moyen[
  indice_reference
]

# Remplacer uniquement les valeurs manquantes
data_complete$traffic_volume[
  data_complete$trafic_impute
] <- trafic_estime[
  data_complete$trafic_impute
]

# Dimensions de la série complète
dim(data_complete)

# Nombre d'observations finales
nrow(data_complete)

# Nombre de valeurs de trafic manquantes
sum(is.na(data_complete$traffic_volume))

# Nombre d'heures imputées
sum(data_complete$trafic_impute)

# Nombre d'observations originales
sum(!data_complete$trafic_impute)

# Vérifier les doublons
sum(duplicated(data_complete$date_time))

# Vérifier la période
range(data_complete$date_time)

# Vérifier la régularité horaire
summary(
  as.numeric(
    diff(data_complete$date_time),
    units = "hours"
  )
)
# Compter les observations par jour après imputation
heures_par_jour_final <- table(
  format(
    data_complete$date_time,
    "%Y-%m-%d",
    tz = "America/Chicago"
  )
)

# Résumé du nombre d'heures par jour
summary(as.numeric(heures_par_jour_final))

# Nombre de journées ayant moins de 12 heures
sum(heures_par_jour_final < 12)


# ============================================================
# FINALISATION : INDEX HORAIRE ET IMPUTATION DU TRAFIC
# ============================================================

# 1. Récupérer les dates conservées
jours_conserves <- as.character(jours_a_conserver$jour)

# Convertir les dates en format Date
dates_conservees <- as.Date(jours_conserves)

# Déterminer la première et la dernière journée
premier_jour <- min(dates_conservees, na.rm = TRUE)
dernier_jour <- max(dates_conservees, na.rm = TRUE)

# Construire les bornes horaires
debut_index <- as.POSIXct(
  paste(format(premier_jour, "%Y-%m-%d"), "00:00:00"),
  format = "%Y-%m-%d %H:%M:%S",
  tz = "America/Chicago"
)

fin_index <- as.POSIXct(
  paste(format(dernier_jour, "%Y-%m-%d"), "23:00:00"),
  format = "%Y-%m-%d %H:%M:%S",
  tz = "America/Chicago"
)

# 2. Construire l'index horaire complet
index_horaire_complet <- seq(
  from = debut_index,
  to = fin_index,
  by = "hour"
)

# Garder uniquement les journées conservées
index_jours_conserves <- index_horaire_complet[
  format(
    index_horaire_complet,
    "%Y-%m-%d",
    tz = "America/Chicago"
  ) %in% jours_conserves
]

# 3. Reconstruire la série complète
data_complete <- data[
  match(index_jours_conserves, data$date_time),
]

data_complete$date_time <- index_jours_conserves

# Identifier les observations imputées
data_complete$trafic_impute <- is.na(
  data_complete$traffic_volume
)

# 4. Construire les variables temporelles
data_complete$jour <- format(
  data_complete$date_time,
  "%Y-%m-%d",
  tz = "America/Chicago"
)

data_complete$jour_semaine <- format(
  data_complete$date_time,
  "%u",
  tz = "America/Chicago"
)

data_complete$heure <- format(
  data_complete$date_time,
  "%H",
  tz = "America/Chicago"
)

data_complete$cle_imputation <- paste(
  data_complete$jour_semaine,
  data_complete$heure,
  sep = "_"
)

# 5. Associer les moyennes de référence
indice_reference <- match(
  data_complete$cle_imputation,
  moyennes_reference$cle_imputation
)

trafic_estime <- moyennes_reference$trafic_moyen[
  indice_reference
]

# Imputer uniquement les valeurs manquantes
data_complete$traffic_volume[
  data_complete$trafic_impute
] <- trafic_estime[
  data_complete$trafic_impute
]

# 6. Bilan général
cat("\n========== BILAN FINAL ==========\n")

cat("Journées conservées :",
    length(unique(data_complete$jour)), "\n")

cat("Observations totales :",
    nrow(data_complete), "\n")

cat("Observations originales :",
    sum(!data_complete$trafic_impute), "\n")

cat("Heures imputées :",
    sum(data_complete$trafic_impute), "\n")

cat("Valeurs manquantes du trafic :",
    sum(is.na(data_complete$traffic_volume)), "\n")

cat("Doublons temporels :",
    sum(duplicated(data_complete$date_time)), "\n")

# 7. Vérifier les heures par journée
heures_par_jour_final <- table(data_complete$jour)

cat("\n========== HEURES PAR JOUR ==========\n")

print(summary(as.numeric(heures_par_jour_final)))

cat("Journées de 23 heures :",
    sum(heures_par_jour_final == 23), "\n")

cat("Journées de 24 heures :",
    sum(heures_par_jour_final == 24), "\n")

cat("Journées de 25 heures :",
    sum(heures_par_jour_final == 25), "\n")

# 8. Vérifier les références utilisées
cat("\nRéférences sans moyenne :",
    sum(is.na(trafic_estime[data_complete$trafic_impute])), "\n")

# 9. Vérifier la période finale
cat("\n========== PERIODE ==========\n")
print(range(data_complete$date_time))

# Calculer le total quotidien du trafic
totaux_quotidiens <- aggregate(
  traffic_volume ~ jour,
  data = data_complete,
  FUN = sum
)

# Vérifier les premières journées
head(totaux_quotidiens)

# Vérifier le nombre de journées
nrow(totaux_quotidiens)
# Convertir les dates en format Date
totaux_quotidiens$jour <- as.Date(
  as.character(totaux_quotidiens$jour)
)

# Trier chronologiquement
totaux_quotidiens <- totaux_quotidiens[
  order(totaux_quotidiens$jour),
]

# Vérifier la période
range(totaux_quotidiens$jour)
# Créer la série temporelle quotidienne
serie_quotidienne <- ts(
  totaux_quotidiens$traffic_volume,
  frequency = 7
)

# Afficher la série temporelle
serie_quotidienne

# Vérifier sa structure
class(serie_quotidienne)
frequency(serie_quotidienne)
start(serie_quotidienne)
end(serie_quotidienne)
# Résumé de la série
summary(serie_quotidienne)

# Nombre de valeurs
length(serie_quotidienne)

# Vérifier les valeurs manquantes
sum(is.na(serie_quotidienne))
# Vérifier les valeurs présentes dans la colonne holiday
table(data_complete$holiday, useNA = "ifany")

# Examiner quelques lignes
head(data_complete[, c("date_time", "jour", "holiday")], 20)

# Compter les valeurs manquantes
sum(is.na(data_complete$holiday))

# Vérifier les valeurs distinctes
unique(data_complete$holiday)
# Regrouper les informations de jours fériés par date
feries_par_jour <- split(
  as.character(data_complete$holiday),
  data_complete$jour
)

# Compter les noms de jours fériés distincts par date
verification_feries <- data.frame(
  jour = names(feries_par_jour),
  nb_noms_feries = sapply(feries_par_jour, function(x) {
    length(unique(x[!is.na(x) & x != "None"]))
  }),
  noms_feries = sapply(feries_par_jour, function(x) {
    valeurs <- unique(x[!is.na(x) & x != "None"])
    paste(valeurs, collapse = ", ")
  })
)

# Afficher les dates ayant plusieurs noms de jours fériés
subset(verification_feries, nb_noms_feries > 1)

# Afficher les dates identifiées comme fériées
subset(verification_feries, nb_noms_feries == 1)

# Créer une correspondance entre chaque date et son jour férié
correspondance_feries <- setNames(
  verification_feries$noms_feries[
    verification_feries$nb_noms_feries == 1
  ],
  verification_feries$jour[
    verification_feries$nb_noms_feries == 1
  ]
)

# Propager le nom du jour férié à toutes les heures de la journée
noms_feries_jour <- correspondance_feries[data_complete$jour]

# Compléter la colonne holiday
jours_feries <- !is.na(noms_feries_jour)

data_complete$holiday[jours_feries] <- noms_feries_jour[jours_feries]

# Remplacer les NA restants par None
data_complete$holiday[is.na(data_complete$holiday)] <- "None"
# Vérifier la répartition finale
table(data_complete$holiday, useNA = "ifany")

# Vérifier qu'il ne reste aucun NA
sum(is.na(data_complete$holiday))

# Vérifier une journée fériée
subset(
  data_complete,
  jour == "2015-07-03",
  select = c(date_time, jour, holiday)
)

# Vérifier le nombre de lignes par jour férié
table(data_complete$jour[data_complete$holiday != "None"])




write.csv(data_complete, "data/processed/metro_hourly_clean.csv", row.names = FALSE)
write.csv(totaux_quotidiens, "data/processed/metro_daily.csv", row.names = FALSE)
saveRDS(serie_quotidienne, "data/processed/metro_daily_ts.rds")