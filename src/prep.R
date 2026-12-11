# ==========================================
# PROJET : SERIES CHRONOLOGIQUES
# Script 1 : Preparation et nettoyage final
# Dataset : Metro Interstate Traffic Volume
# ==========================================

# ------------------------------------------
# 0. CHEMINS DU PROJET ET FUSEAU HORAIRE
# ------------------------------------------
proj_dir <- paste0(
  "D:/Studies uni/M1/serie chrono/Projet/",
  "metro-traffic-forecasting"
)
raw_path <- file.path(
  proj_dir,
  "data/raw/Metro_Interstate_Traffic_Volume.csv"
)
out_dir <- file.path(proj_dir, "data/processed")
tz_chi  <- "America/Chicago"

if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}

# ------------------------------------------
# 1. CHARGEMENT ET CONVERSION TEMPORELLE
# ------------------------------------------
data <- read.csv(raw_path, stringsAsFactors = FALSE)

data$date_time <- as.POSIXct(
  data$date_time,
  format = "%Y-%m-%d %H:%M:%S",
  tz = tz_chi
)

data <- data[order(data$date_time), ]

# ------------------------------------------
# 2. SUPPRESSION DES DOUBLONS HORAIRES
# ------------------------------------------
data <- data[!duplicated(data$date_time), ]

# ------------------------------------------
# 3. PERIODE CONTINUE SANS SAUTS DE JOURS
# ------------------------------------------
# A partir du 2016-03-04 : 0 jour absent et 0 jour < 12h (calendrier exact)
date_debut <- as.POSIXct("2016-03-04 00:00:00", tz = tz_chi)
data <- data[data$date_time >= date_debut, ]
data <- data[order(data$date_time), ]

# ------------------------------------------
# 4. FILTRAGE (< 12 HEURES) [REGLE CONSERVEE]
# ------------------------------------------
data$jour <- format(data$date_time, "%Y-%m-%d", tz = tz_chi)

heures_par_jour <- as.data.frame(table(data$jour))
names(heures_par_jour) <- c("jour", "nb_heures")

jours_a_exclure   <- heures_par_jour[heures_par_jour$nb_heures < 12, ]
jours_a_conserver <- heures_par_jour[heures_par_jour$nb_heures >= 12, ]

data <- data[data$jour %in% jours_a_conserver$jour, ]
data <- data[order(data$date_time), ]

# ------------------------------------------
# 5. MOYENNES DE REFERENCE (SEMAINE x HEURE)
# ------------------------------------------
data$jour_semaine   <- format(data$date_time, "%u", tz = tz_chi)
data$heure          <- format(data$date_time, "%H", tz = tz_chi)
data$cle_imputation <- paste(data$jour_semaine, data$heure, sep = "_")

moyennes_reference <- aggregate(
  traffic_volume ~ cle_imputation,
  data = data,
  FUN = mean
)
names(moyennes_reference)[2] <- "trafic_moyen"

# ------------------------------------------
# 6. INDEX HORAIRE ET IMPUTATION
# ------------------------------------------
jours_conserves  <- as.character(jours_a_conserver$jour)
dates_conservees <- as.Date(jours_conserves)

debut_str <- paste(
  format(min(dates_conservees, na.rm = TRUE), "%Y-%m-%d"),
  "00:00:00"
)
fin_str <- paste(
  format(max(dates_conservees, na.rm = TRUE), "%Y-%m-%d"),
  "23:00:00"
)

debut_index <- as.POSIXct(
  debut_str,
  format = "%Y-%m-%d %H:%M:%S",
  tz = tz_chi
)
fin_index <- as.POSIXct(
  fin_str,
  format = "%Y-%m-%d %H:%M:%S",
  tz = tz_chi
)

index_horaire_complet <- seq(
  from = debut_index,
  to = fin_index,
  by = "hour"
)

jours_idx <- format(index_horaire_complet, "%Y-%m-%d", tz = tz_chi)
index_jours_conserves <- index_horaire_complet[
  jours_idx %in% jours_conserves
]

# Reconstruire la serie horaire et imputer les heures manquantes
data_complete <- data[match(index_jours_conserves, data$date_time), ]
data_complete$date_time     <- index_jours_conserves
data_complete$trafic_impute <- is.na(data_complete$traffic_volume)

data_complete$jour <- format(
  data_complete$date_time,
  "%Y-%m-%d",
  tz = tz_chi
)
data_complete$jour_semaine <- format(
  data_complete$date_time,
  "%u",
  tz = tz_chi
)
data_complete$heure <- format(
  data_complete$date_time,
  "%H",
  tz = tz_chi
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

# ------------------------------------------
# 7. PROPAGATION DES JOURS FERIES (holiday)
# ------------------------------------------
feries_par_jour <- split(
  as.character(data_complete$holiday),
  data_complete$jour
)

noms_feries <- sapply(feries_par_jour, function(x) {
  vals <- unique(x[!is.na(x) & x != "None"])
  if (length(vals) == 0) "None" else paste(vals, collapse = ", ")
})

data_complete$holiday <- unname(noms_feries[data_complete$jour])

# ------------------------------------------
# 8. AGREGATION QUOTIDIENNE ET OBJET ts
# ------------------------------------------
# Normalisation sur 24h (mean * 24) pour eviter les artefacts DST (23h/25h)
totaux_quotidiens <- aggregate(
  traffic_volume ~ jour,
  data = data_complete,
  FUN = function(x) mean(x) * 24
)

totaux_quotidiens$jour <- as.Date(as.character(totaux_quotidiens$jour))
totaux_quotidiens <- totaux_quotidiens[
  order(totaux_quotidiens$jour),
]

# Ajouter le statut ferie et le nombre d'heures imputees par jour
nb_imp_jour <- aggregate(
  trafic_impute ~ jour,
  data = data_complete,
  FUN = sum
)
nb_imp_jour$jour <- as.Date(as.character(nb_imp_jour$jour))

totaux_quotidiens <- merge(
  totaux_quotidiens,
  nb_imp_jour,
  by = "jour",
  sort = FALSE
)
totaux_quotidiens <- totaux_quotidiens[
  order(totaux_quotidiens$jour),
]
totaux_quotidiens$holiday <- unname(
  noms_feries[as.character(totaux_quotidiens$jour)]
)
col_imp <- names(totaux_quotidiens) == "trafic_impute"
names(totaux_quotidiens)[col_imp] <- "nb_heures_imputees"

# Controles finaux avant creation de l'objet ts
stopifnot(sum(is.na(totaux_quotidiens$traffic_volume)) == 0)
stopifnot(all(diff(totaux_quotidiens$jour) == 1))
stopifnot(min(totaux_quotidiens$traffic_volume) > 0)

# Objet ts aligne sur le jour de la semaine (1 = lundi ... 7 = dimanche)
debut_wday <- as.numeric(format(min(totaux_quotidiens$jour), "%u"))
serie_quotidienne <- ts(
  totaux_quotidiens$traffic_volume,
  start = c(1, debut_wday),
  frequency = 7
)

# ------------------------------------------
# 9. SAUVEGARDE DANS data/processed
# ------------------------------------------
# Formater date_time en texte pour conserver "00:00:00" a minuit dans le CSV
data_export <- data_complete
data_export$date_time <- format(
  data_export$date_time,
  "%Y-%m-%d %H:%M:%S",
  tz = tz_chi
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

cat("Preparation terminee. Fichiers sauvegardes dans :\n", out_dir, "\n")