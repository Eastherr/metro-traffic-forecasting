# ============================================================
# PROJET : SERIES CHRONOLOGIQUES
# Dataset : Metro Interstate Traffic Volume
# PHASE 1 : PREPARATION DES DONNEES (src/prep.R)
# ============================================================

# ------------------------------------------------------------
# 0. CHEMINS D'ENTREE ET DE SORTIE (VS CODE)
# ------------------------------------------------------------

proj_dir <- paste0(
  "D:/Studies uni/M1/serie chrono/Projet/",
  "metro-traffic-forecasting"
)
raw_path <- file.path(
  proj_dir,
  "data/raw/Metro_Interstate_Traffic_Volume.csv"
)
out_dir <- file.path(proj_dir, "data/processed")

if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}

# ------------------------------------------------------------
# 1. CHARGEMENT ET CONVERSION TEMPORELLE
# ------------------------------------------------------------

data <- read.csv(raw_path, stringsAsFactors = FALSE)

data$date_time <- as.POSIXct(
  data$date_time,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "America/Chicago"
)

# ------------------------------------------------------------
# 2. SUPPRESSION DES DOUBLONS ET TRI CHRONOLOGIQUE
# ------------------------------------------------------------

data <- data[!duplicated(data$date_time), ]
data <- data[order(data$date_time), ]

# ------------------------------------------------------------
# 3. CONSERVATION DE LA PERIODE APRES LA GRANDE INTERRUPTION
# ------------------------------------------------------------

date_debut <- as.POSIXct(
  "2015-06-11 20:00:00",
  tz = "America/Chicago"
)

data <- data[data$date_time >= date_debut, ]
data <- data[order(data$date_time), ]

# ------------------------------------------------------------
# 4. FILTRAGE DES JOURNEES (>= 12 OBSERVATIONS PAR JOUR)
# ------------------------------------------------------------

data$jour <- format(
  data$date_time,
  format = "%Y-%m-%d",
  tz = "America/Chicago"
)

heures_par_jour <- as.data.frame(table(data$jour))
names(heures_par_jour) <- c("jour", "nb_heures")

jours_a_conserver <- heures_par_jour[
  heures_par_jour$nb_heures >= 12,
]

data <- data[data$jour %in% jours_a_conserver$jour, ]
data <- data[order(data$date_time), ]

# ------------------------------------------------------------
# 5. MOYENNES DE REFERENCE (JOUR DE SEMAINE + HEURE)
# ------------------------------------------------------------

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
data$cle_imputation <- paste(
  data$jour_semaine,
  data$heure,
  sep = "_"
)

moyennes_reference <- aggregate(
  traffic_volume ~ cle_imputation,
  data = data,
  FUN = mean
)
names(moyennes_reference)[2] <- "trafic_moyen"

# ------------------------------------------------------------
# 6. INDEX HORAIRE COMPLET ET IMPUTATION DES HEURES ABSENTES
# ------------------------------------------------------------

jours_conserves  <- as.character(jours_a_conserver$jour)
dates_conservees <- as.Date(jours_conserves)

premier_jour <- min(dates_conservees, na.rm = TRUE)
dernier_jour <- max(dates_conservees, na.rm = TRUE)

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

index_horaire_complet <- seq(
  from = debut_index,
  to = fin_index,
  by = "hour"
)

jours_index <- format(
  index_horaire_complet,
  "%Y-%m-%d",
  tz = "America/Chicago"
)
index_jours_conserves <- index_horaire_complet[
  jours_index %in% jours_conserves
]

data_complete <- data[
  match(index_jours_conserves, data$date_time),
]
data_complete$date_time     <- index_jours_conserves
data_complete$trafic_impute <- is.na(data_complete$traffic_volume)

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

indice_reference <- match(
  data_complete$cle_imputation,
  moyennes_reference$cle_imputation
)
trafic_estime <- moyennes_reference$trafic_moyen[indice_reference]

data_complete$traffic_volume[data_complete$trafic_impute] <-
  trafic_estime[data_complete$trafic_impute]

# ------------------------------------------------------------
# 7. PROPAGATION DES JOURS FERIES SUR TOUTE LA JOURNEE
# ------------------------------------------------------------

feries_par_jour <- split(
  as.character(data_complete$holiday),
  data_complete$jour
)

verification_feries <- data.frame(
  jour = names(feries_par_jour),
  nb_noms_feries = sapply(feries_par_jour, function(x) {
    length(unique(x[!is.na(x) & x != "None"]))
  }),
  noms_feries = sapply(feries_par_jour, function(x) {
    valeurs <- unique(x[!is.na(x) & x != "None"])
    paste(valeurs, collapse = ", ")
  }),
  stringsAsFactors = FALSE
)

valide_ferie <- verification_feries$nb_noms_feries == 1
correspondance_feries <- setNames(
  verification_feries$noms_feries[valide_ferie],
  verification_feries$jour[valide_ferie]
)

noms_feries_jour <- correspondance_feries[data_complete$jour]
jours_feries     <- !is.na(noms_feries_jour)

data_complete$holiday[jours_feries] <- noms_feries_jour[jours_feries]
data_complete$holiday[is.na(data_complete$holiday)] <- "None"

# ------------------------------------------------------------
# 8. AGREGATION QUOTIDIENNE ET SERIE TEMPORELLE
# ------------------------------------------------------------

totaux_quotidiens <- aggregate(
  traffic_volume ~ jour,
  data = data_complete,
  FUN = sum
)
totaux_quotidiens$jour <- as.Date(as.character(totaux_quotidiens$jour))
totaux_quotidiens <- totaux_quotidiens[
  order(totaux_quotidiens$jour),
]

serie_quotidienne <- ts(
  totaux_quotidiens$traffic_volume,
  frequency = 7
)

# ------------------------------------------------------------
# 9. EXPORT ET SAUVEGARDE DANS data/processed/
# ------------------------------------------------------------

data_export <- data_complete
data_export$date_time <- format(
  data_export$date_time,
  "%Y-%m-%d %H:%M:%S",
  tz = "America/Chicago"
)

write.csv(
  data_export,
  file.path(out_dir, "metro_hourly_clean.csv"),
  row.names = FALSE
)
saveRDS(
  data_complete,
  file.path(out_dir, "metro_hourly_clean.rds")
)
write.csv(
  totaux_quotidiens,
  file.path(out_dir, "metro_daily.csv"),
  row.names = FALSE
)
saveRDS(
  serie_quotidienne,
  file.path(out_dir, "metro_daily_ts.rds")
)

cat("========== BILAN PREPARATION ==========\n")
cat("Journees conservees :", length(unique(data_complete$jour)), "\n")
cat("Observations horaires :", nrow(data_complete), "\n")
cat("Heures imputees :", sum(data_complete$trafic_impute), "\n")
cat("Preparation terminee. Fichiers sauvegardes dans :\n", out_dir, "\n")