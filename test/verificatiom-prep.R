# ==========================================
# PROJET : SERIES CHRONOLOGIQUES
# Script 2 : Verifications brutes et traitees
# ==========================================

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

# ==========================================
# PARTIE A : VERIFICATIONS DONNEES BRUTES
# ==========================================
cat("\n=== VERIFICATIONS DONNEES BRUTES ===\n")
raw <- read.csv(raw_path, stringsAsFactors = FALSE)
cat("Dimensions brutes :", dim(raw), "\n")
str(raw)

raw$date_time <- as.POSIXct(
  raw$date_time,
  format = "%Y-%m-%d %H:%M:%S",
  tz = tz_chi
)
cat(
  "Type date_time :", class(raw$date_time),
  "| Fuseau :", attr(raw$date_time, "tzone"), "\n"
)
cat("Plage brute :", as.character(range(raw$date_time)), "\n")

# 1. Doublons bruts et differences de traffic_volume
nb_doublons <- sum(duplicated(raw$date_time))
nb_dates_dupliquees <- length(
  unique(raw$date_time[duplicated(raw$date_time)])
)
cat(
  "Lignes dupliquees :", nb_doublons,
  "| Horodatages distincts :", nb_dates_dupliquees, "\n"
)

doublons <- raw[
  duplicated(raw$date_time) | duplicated(raw$date_time, fromLast = TRUE),
]
if (nrow(doublons) > 0) {
  trafic_doublons <- aggregate(
    traffic_volume ~ date_time,
    data = doublons,
    FUN = function(x) length(unique(x))
  )
  nb_diff <- sum(trafic_doublons$traffic_volume > 1)
  cat("Doublons avec traffic_volume different (ex. DST) :", nb_diff, "\n")
  if (nb_diff > 0) {
    print(head(trafic_doublons[trafic_doublons$traffic_volume > 1, ]))
  }
}

raw_dedup <- raw[!duplicated(raw$date_time), ]
raw_dedup <- raw_dedup[order(raw_dedup$date_time), ]
cat(
  "Doublons restants apres deduplication :",
  sum(duplicated(raw_dedup$date_time)), "\n"
)

# 2. Interruptions > 24h avant filtrage
ecarts <- diff(raw_dedup$date_time)
interruptions <- data.frame(
  derniere_date = raw_dedup$date_time[-nrow(raw_dedup)],
  date_suivante = raw_dedup$date_time[-1],
  ecart_heures  = as.numeric(ecarts, units = "hours")
)
grandes_interruptions <- interruptions[interruptions$ecart_heures > 24, ]
cat("\n--- Grandes interruptions (> 24h) ---\n")
print(grandes_interruptions)
print(head(interruptions[order(-interruptions$ecart_heures), ], 10))

# 3. Periode apres 2015-06-11 20:00:00
date_debut <- as.POSIXct("2015-06-11 20:00:00", tz = tz_chi)
sub_data <- raw_dedup[raw_dedup$date_time >= date_debut, ]
ecarts_restants <- as.numeric(diff(sub_data$date_time), units = "hours")
cat(
  "\nInterruptions > 24h apres 2015-06-11 :",
  sum(ecarts_restants > 24), "\n"
)

# 4. Completude journaliere (< 12h vs >= 12h) et jours absents
sub_data$jour <- format(sub_data$date_time, "%Y-%m-%d", tz = tz_chi)
heures_par_jour <- as.data.frame(table(sub_data$jour))
names(heures_par_jour) <- c("jour", "nb_heures")

cat("\nResume observations par jour (avant filtre 12h) :\n")
print(summary(heures_par_jour$nb_heures))
print(table(heures_par_jour$nb_heures))

jours_a_exclure   <- heures_par_jour[heures_par_jour$nb_heures < 12, ]
jours_a_conserver <- heures_par_jour[heures_par_jour$nb_heures >= 12, ]

cat("Journees avec 24 obs :", sum(heures_par_jour$nb_heures == 24), "\n")
cat("Journees >= 18 obs   :", sum(heures_par_jour$nb_heures >= 18), "\n")
cat("Journees < 12 obs (exclues)    :", nrow(jours_a_exclure), "\n")
cat("Journees >= 12 obs (conservees):", nrow(jours_a_conserver), "\n")

calendrier <- seq.Date(
  as.Date(min(sub_data$jour)),
  as.Date(max(sub_data$jour)),
  by = "day"
)
jours_absents <- setdiff(as.character(calendrier), unique(sub_data$jour))
cat("Journees totalement absentes :", length(jours_absents), "\n")

# 5. Heures manquantes SANS setdiff() (conserve POSIXct)
sub_conserve <- sub_data[sub_data$jour %in% jours_a_conserver$jour, ]
index_horaire <- seq(
  from = min(sub_conserve$date_time),
  to = max(sub_conserve$date_time),
  by = "hour"
)

heures_manquantes <- index_horaire[
  !(index_horaire %in% sub_conserve$date_time)
]
jours_hm <- format(heures_manquantes, "%Y-%m-%d", tz = tz_chi)
nb_hm_jour <- as.data.frame(table(jours_hm))
names(nb_hm_jour) <- c("jour", "nb_heures_manquantes")

manquantes_conserves <- nb_hm_jour[
  nb_hm_jour$jour %in% jours_a_conserver$jour,
]
cat(
  "Heures manquantes sur journees >= 12h :",
  sum(manquantes_conserves$nb_heures_manquantes), "\n"
)

# Effectifs par cle d'imputation (jour_semaine x heure)
sub_conserve$cle <- paste(
  format(sub_conserve$date_time, "%u", tz = tz_chi),
  format(sub_conserve$date_time, "%H", tz = tz_chi),
  sep = "_"
)
eff_ref <- aggregate(traffic_volume ~ cle, data = sub_conserve, FUN = length)
cat("Nombre de cles d'imputation (attendu 168) :", nrow(eff_ref), "\n")
print(summary(eff_ref$traffic_volume))

# 6. Verification DST (changements d'heure 23h / 25h)
dates_test <- c("2017-03-12", "2018-03-11")
for (d in dates_test) {
  heures <- sort(sub_conserve$date_time[sub_conserve$jour == d])
  if (length(heures) > 0) {
    cat("\nVerification DST :", d, "(nb obs =", length(heures), ")\n")
    print(data.frame(
      heure = format(heures, "%H:%M %Z"),
      ecart_h = c(NA, as.numeric(diff(heures), units = "hours"))
    ))
  }
}

# ==========================================
# PARTIE B : VERIFICATIONS DONNEES TRAITEES
# ==========================================
cat("\n=== VERIFICATIONS DONNEES TRAITEES ===\n")

hourly <- read.csv(
  file.path(out_dir, "metro_hourly_clean.csv"),
  stringsAsFactors = FALSE
)
daily <- read.csv(
  file.path(out_dir, "metro_daily.csv"),
  stringsAsFactors = FALSE
)
ts_day <- readRDS(file.path(out_dir, "metro_daily_ts.rds"))

hourly$date_time <- as.POSIXct(
  hourly$date_time,
  format = "%Y-%m-%d %H:%M:%S",
  tz = tz_chi
)
daily$jour <- as.Date(daily$jour)

# 1. Controles horaires
cat("--- Serie horaire nettoyee ---\n")
cat("Observations totales    :", nrow(hourly), "\n")
cat("Observations originales :", sum(!hourly$trafic_impute), "\n")
cat("Heures imputees         :", sum(hourly$trafic_impute), "\n")
cat("NA sur traffic_volume   :", sum(is.na(hourly$traffic_volume)), "\n")
cat("NA sur holiday          :", sum(is.na(hourly$holiday)), "\n")
cat("Doublons date_time      :", sum(duplicated(hourly$date_time)), "\n")

hpj_final <- table(hourly$jour)
cat("Journees conservees :", length(hpj_final), "\n")
cat(
  "23h :", sum(hpj_final == 23),
  "| 24h :", sum(hpj_final == 24),
  "| 25h :", sum(hpj_final == 25), "\n"
)
cat("Journees < 12h restantes :", sum(hpj_final < 12), "\n")

feries_par_jour <- split(hourly$holiday, hourly$jour)
nb_noms_feries <- sapply(
  feries_par_jour,
  function(x) length(unique(x[x != "None"]))
)
cat("Jours avec > 1 nom ferie :", sum(nb_noms_feries > 1), "\n")
cat("Exemple jour ferie (2015-07-03) :\n")
print(head(
  subset(
    hourly,
    jour == "2015-07-03",
    select = c(date_time, jour, holiday)
  ),
  5
))

# 2. Controles quotidiens
cat("\n--- Serie quotidienne ---\n")
cat("Nombre de jours :", nrow(daily), "\n")
cat(
  "Periode :", as.character(min(daily$jour)),
  "->", as.character(max(daily$jour)), "\n"
)
cat("NA quotidiens :", sum(is.na(daily$traffic_volume)), "\n")
cat(
  "Minimum (> 0 requis pour Box-Cox, Ch. 3) :",
  min(daily$traffic_volume), "\n"
)

ecarts_jours <- as.numeric(diff(daily$jour))
cat("Sauts de calendrier (> 1 jour) :", sum(ecarts_jours > 1), "\n")
if (sum(ecarts_jours > 1) > 0) {
  idx_sauts <- which(ecarts_jours > 1)
  print(data.frame(
    avant = daily$jour[idx_sauts],
    apres = daily$jour[idx_sauts + 1],
    jours_manquants = ecarts_jours[idx_sauts] - 1
  ))
}

# 3. Controles de l'objet ts (TP1 §2 & §4)
cat("\n--- Objet ts quotidien ---\n")
cat(
  "Classe :", class(ts_day),
  "| Frequence :", frequency(ts_day),
  "| Longueur :", length(ts_day), "\n"
)
cat(
  "Start :", paste(start(ts_day), collapse = ", "),
  "| End :", paste(end(ts_day), collapse = ", "), "\n"
)
print(summary(ts_day))
