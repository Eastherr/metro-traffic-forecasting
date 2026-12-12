# ============================================================
# PHASE 2 : ANALYSE EXPLORATOIRE DE LA SERIE TEMPORELLE
# Conforme au polycopie (Ch. 1, 2, 3, 10 & TP 1)
# ============================================================

# Nettoyage initial (evite les images corrompues ou sink bloques)
graphics.off()
while (sink.number() > 0) sink()

# ------------------------------------------------------------
# 0. CONFIGURATION, PACKAGES ET CHARGEMENT DES DONNEES
# ------------------------------------------------------------

proj_dir <- paste0(
  "D:/Studies uni/M1/serie chrono/Projet/",
  "metro-traffic-forecasting"
)

processed_dir <- file.path(proj_dir, "data/processed")
analysed_dir  <- file.path(proj_dir, "data/analysed")
fig_dir       <- file.path(proj_dir, "figures")
rep_dir       <- file.path(proj_dir, "reports")

for (d in c(analysed_dir, fig_dir, rep_dir)) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}

for (pkg in c("forecast", "MASS")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}
library(forecast)
library(MASS)

# Fonction securisee : ferme toujours le PNG meme en cas d'erreur
save_png <- function(
  filename, plot_code, width = 1200, height = 700, res = 120
) {
  filepath <- file.path(fig_dir, filename)
  png(filepath, width = width, height = height, res = res)
  on.exit(dev.off(), add = TRUE)
  plot_code()
}

# Lecture des donnees issues de prep.R
data_complete <- readRDS(
  file.path(processed_dir, "metro_hourly_clean.rds")
)
totaux_quotidiens <- read.csv(
  file.path(processed_dir, "metro_daily.csv"),
  stringsAsFactors = FALSE
)

# Fuseau local America/Chicago (evite le decalage UTC de as.Date)
data_complete$jour <- as.Date(
  data_complete$date_time,
  tz = "America/Chicago"
)
totaux_quotidiens$jour <- as.Date(totaux_quotidiens$jour)
totaux_quotidiens <- totaux_quotidiens[
  order(totaux_quotidiens$jour),
]

# Calendrier quotidien complet et variables exogenes
calendrier <- data.frame(
  jour = seq(
    min(totaux_quotidiens$jour),
    max(totaux_quotidiens$jour),
    by = "day"
  )
)

serie_p2 <- merge(
  calendrier,
  totaux_quotidiens[, c("jour", "traffic_volume")],
  by = "jour",
  all.x = TRUE
)

# Objet ts (frequency = 7, TP 1 §2) + interpolation des jours absents
jour_depart <- as.integer(format(min(serie_p2$jour), "%u"))
x_brute_ts <- ts(
  serie_p2$traffic_volume,
  start = c(1, jour_depart),
  frequency = 7
)
x_ts <- forecast::na.interp(x_brute_ts)

serie_p2$traffic_corrige <- as.numeric(x_ts)
serie_p2$est_interpole   <- is.na(serie_p2$traffic_volume)

# Jour de semaine via %u (1..7), independant de la langue du PC
serie_p2$jour_semaine <- factor(
  as.integer(format(serie_p2$jour, "%u")),
  levels = 1:7,
  labels = c(
    "lundi", "mardi", "mercredi", "jeudi",
    "vendredi", "samedi", "dimanche"
  )
)
serie_p2$annee    <- format(serie_p2$jour, "%Y")
serie_p2$mois_num <- as.integer(format(serie_p2$jour, "%m"))

# Agregation journaliere des jours feries
feries_quotidiens <- aggregate(
  holiday ~ jour,
  data = data_complete,
  FUN = function(x) {
    any(
      !is.na(x) &
        trimws(tolower(as.character(x))) != "none" &
        trimws(as.character(x)) != ""
    )
  }
)
names(feries_quotidiens)[2] <- "ferie"

# Agregation journaliere des jours de neige
neige_quotidienne <- aggregate(
  snow_1h ~ jour,
  data = data_complete,
  FUN = function(x) {
    if (all(is.na(x))) FALSE else any(x > 0, na.rm = TRUE)
  }
)
names(neige_quotidienne)[2] <- "neige"

serie_p2 <- merge(serie_p2, feries_quotidiens, by = "jour", all.x = TRUE)
serie_p2 <- merge(serie_p2, neige_quotidienne, by = "jour", all.x = TRUE)
serie_p2$ferie[is.na(serie_p2$ferie)] <- FALSE
serie_p2$neige[is.na(serie_p2$neige)] <- FALSE

serie_p2$ferie <- factor(
  serie_p2$ferie,
  levels = c(FALSE, TRUE),
  labels = c("Non ferie", "Ferie")
)
serie_p2$neige <- factor(
  serie_p2$neige,
  levels = c(FALSE, TRUE),
  labels = c("Sans neige", "Avec neige")
)


# ============================================================
# EXECUTION DE LA PHASE 2 + GENERATION DU RAPPORT
# ============================================================

rapport_path <- file.path(rep_dir, "rapport_phase2_exploratoire.txt")
sink(rapport_path, split = TRUE)

tryCatch({

  # ----------------------------------------------------------
  # 1. SERIE, NIVEAU, CYCLES, FERIES ET NEIGE (Ch. 1, 3, TP 1)
  # ----------------------------------------------------------
  cat("============================================================\n")
  cat("1. DESCRIPTION : NIVEAU, JOURS MANQUANTS, FERIES, NEIGE\n")
  cat("============================================================\n")
  cat(
    "Periode couverte :",
    as.character(min(serie_p2$jour)),
    "au",
    as.character(max(serie_p2$jour)),
    "\n"
  )
  cat("Nombre de jours (calendrier) :", nrow(serie_p2), "\n")
  cat("Jours absents interpoles :", sum(serie_p2$est_interpole), "\n")
  if (any(serie_p2$est_interpole)) {
    print(serie_p2$jour[serie_p2$est_interpole])
  }
  cat("\nResume du trafic quotidien :\n")
  print(summary(serie_p2$traffic_corrige))

  # Tendance lissee (LOESS) pour decrire le niveau
  modele_loess   <- loess(traffic_corrige ~ as.numeric(jour), data = serie_p2)
  tendance_loess <- fitted(modele_loess)

  # Figure 1 : Serie quotidienne + niveau LOESS + feries + neige
  save_png("01_serie_quotidienne_niveau_evenements.png", function() {
    plot(
      serie_p2$jour,
      serie_p2$traffic_corrige,
      type = "l",
      col = "gray55",
      lwd = 1,
      xlab = "Date",
      ylab = "Volume journalier de trafic",
      main = "Trafic journalier : niveau, jours feries et neige"
    )
    lines(serie_p2$jour, tendance_loess, col = "navy", lwd = 2.2)
    points(
      serie_p2$jour[serie_p2$ferie == "Ferie"],
      serie_p2$traffic_corrige[serie_p2$ferie == "Ferie"],
      col = "red",
      pch = 17,
      cex = 1.1
    )
    points(
      serie_p2$jour[serie_p2$neige == "Avec neige"],
      serie_p2$traffic_corrige[serie_p2$neige == "Avec neige"],
      col = "deepskyblue3",
      pch = 19,
      cex = 0.85
    )
    legend(
      "bottomleft",
      legend = c(
        "Trafic journalier",
        "Niveau lisse (LOESS)",
        "Jour ferie",
        "Jour de neige"
      ),
      col = c("gray55", "navy", "red", "deepskyblue3"),
      lty = c(1, 1, NA, NA),
      lwd = c(1, 2.2, NA, NA),
      pch = c(NA, NA, 17, 19),
      bty = "n",
      cex = 0.9
    )
    grid()
  })

  # Cycle annuel : moyennes mensuelles
  moyennes_mensuelles <- aggregate(
    traffic_corrige ~ annee + mois_num,
    data = serie_p2,
    FUN = mean
  )
  moyennes_mensuelles$date <- as.Date(
    paste(
      moyennes_mensuelles$annee,
      sprintf("%02d", moyennes_mensuelles$mois_num),
      "01",
      sep = "-"
    )
  )
  moyennes_mensuelles <- moyennes_mensuelles[
    order(moyennes_mensuelles$date),
  ]

  profil_mensuel <- aggregate(
    traffic_corrige ~ mois_num,
    data = serie_p2,
    FUN = mean
  )

  cat("\n--- Cycle annuel (moyennes par mois de l'annee) ---\n")
  print(profil_mensuel)

  cat("\n--- Effet descriptif : jours feries ---\n")
  print(table(serie_p2$ferie))
  print(aggregate(
    traffic_corrige ~ ferie,
    data = serie_p2,
    FUN = function(x) {
      c(Moyenne = mean(x), Mediane = median(x), Ecart_type = sd(x))
    }
  ))

  cat("\n--- Effet descriptif : jours de neige ---\n")
  print(table(serie_p2$neige))
  print(aggregate(
    traffic_corrige ~ neige,
    data = serie_p2,
    FUN = function(x) {
      c(Moyenne = mean(x), Mediane = median(x), Ecart_type = sd(x))
    }
  ))

  # Figure 2 : Cycle annuel + comparaison jours feries & neige
  save_png("02_cycle_annuel_feries_neige.png", function() {
    par(mfrow = c(1, 3))
    plot(
      moyennes_mensuelles$date,
      moyennes_mensuelles$traffic_corrige,
      type = "b",
      pch = 19,
      col = "blue",
      lwd = 1.6,
      xlab = "Date",
      ylab = "Trafic journalier moyen",
      main = "(a) Cycle annuel (moyennes mensuelles)"
    )
    grid()
    boxplot(
      traffic_corrige ~ ferie,
      data = serie_p2,
      col = c("lightgray", "tomato"),
      xlab = "",
      ylab = "Volume journalier",
      main = "(b) Trafic selon les jours feries"
    )
    boxplot(
      traffic_corrige ~ neige,
      data = serie_p2,
      col = c("lightgray", "skyblue"),
      xlab = "",
      ylab = "Volume journalier",
      main = "(c) Trafic selon la neige"
    )
  }, width = 1400, height = 520)

  # Decomposition classique (Ch. 3 §3.4 / TP 1 §5, Fig. 3.5)
  dec <- decompose(x_ts, type = "additive")
  cat("\n--- Coefficients saisonniers hebdomadaires (decompose) ---\n")
  print(round(dec$figure, 2))

  save_png("03_decomposition_hebdomadaire.png", function() {
    plot(dec)
  }, width = 1100, height = 800)

  # Periodogramme (Ch. 10 §10.2) pour confirmer les frequences
  x_centree <- as.numeric(x_ts) - mean(as.numeric(x_ts))
  save_png("04_periodogramme_cycles.png", function() {
    pg <- spec.pgram(
      x_centree,
      taper = 0,
      detrend = TRUE,
      fast = FALSE,
      xlab = "Frequence (cycles par jour)",
      ylab = "I(w)",
      main = "Periodogramme : cycles hebdomadaire (1/7) et annuel"
    )
    abline(v = c(1 / 7, 2 / 7), col = c("red", "orange"), lty = c(2, 3))
    legend(
      "topright",
      legend = c("w = 1/7 (7 jours)", "w = 2/7 (3.5 jours)"),
      col = c("red", "orange"),
      lty = c(2, 3),
      bty = "n"
    )
    ord <- order(pg$spec, decreasing = TRUE)[1:5]
    cat("\n--- Top 5 frequences du periodogramme (Ch. 10) ---\n")
    print(data.frame(
      frequence = round(pg$freq[ord], 5),
      periode_jours = round(1 / pg$freq[ord], 1),
      intensite = round(pg$spec[ord], 1)
    ))
  })

  # ----------------------------------------------------------
  # 2. BOITES A MOUSTACHES PAR JOUR DE LA SEMAINE (Ch. 3 §3.4)
  # ----------------------------------------------------------
  save_png("05_boxplot_jour_semaine.png", function() {
    boxplot(
      traffic_corrige ~ jour_semaine,
      data = serie_p2,
      col = "lightblue",
      xlab = "Jour de la semaine",
      ylab = "Volume journalier de trafic",
      main = "Distribution du trafic selon le jour de la semaine"
    )
    grid(nx = NA, ny = NULL)
  })

  # ----------------------------------------------------------
  # 3. REGRESSION SUR LES JOURS DE LA SEMAINE (Ch. 3 §3.2)
  # ----------------------------------------------------------
  cat("\n============================================================\n")
  cat("2. REGRESSION SUR LES JOURS DE LA SEMAINE (EFFET HEBDO)\n")
  cat("============================================================\n")
  modele_jours <- lm(traffic_corrige ~ jour_semaine, data = serie_p2)
  print(summary(modele_jours))

  # ----------------------------------------------------------
  # 4. ACF DE LA SERIE BRUTE : RETARDS 7, 14, 21 (Ch. 2, TP 1 §4)
  # ----------------------------------------------------------
  acf_res  <- acf(as.numeric(x_ts), lag.max = 28, plot = FALSE)
  lags     <- 1:28
  valeurs  <- as.numeric(acf_res$acf)[2:29]
  limite   <- 1.96 / sqrt(length(x_ts))
  couleurs <- ifelse(lags %in% c(7, 14, 21, 28), "red", "black")

  cat("\n============================================================\n")
  cat("3. ACF DE LA SERIE BRUTE AUX RETARDS 7, 14, 21, 28\n")
  cat("============================================================\n")
  print(data.frame(
    retard_jours = c(7, 14, 21, 28),
    acf_empirique = round(valeurs[c(7, 14, 21, 28)], 4)
  ))
  cat("Seuil +/- 1.96/sqrt(n) = +/-", round(limite, 4), "\n")

  save_png("06_acf_serie_brute_retards_7_14_21.png", function() {
    plot(
      lags,
      valeurs,
      type = "h",
      lwd = 2.5,
      col = couleurs,
      ylim = range(c(-0.4, 0.9, valeurs, -limite, limite)),
      xlab = "Retard h (en jours)",
      ylab = "Autocorrelation empirique",
      main = "ACF de la serie brute (retards 7, 14, 21, 28 en rouge)",
      xaxt = "n"
    )
    axis(1, at = 1:28)
    abline(h = 0)
    abline(h = c(-limite, limite), col = "blue", lty = 2)
    points(
      c(7, 14, 21, 28),
      valeurs[c(7, 14, 21, 28)],
      col = "red",
      pch = 19,
      cex = 1.2
    )
  })

  # ----------------------------------------------------------
  # 5. TRANSFORMATION DE BOX-COX : PREUVES (Ch. 3 §3.6, TP 1 §5)
  # ----------------------------------------------------------
  cat("\n============================================================\n")
  cat("4. DECISION BOX-COX POUR LA VARIANCE (PREUVES A L'APPUI)\n")
  cat("============================================================\n")

  # Preuve 1 : Amplitude vs niveau par annee (Exemple 3.1)
  stats_annuelles <- aggregate(
    traffic_corrige ~ annee,
    data = serie_p2,
    FUN = function(v) {
      c(
        niveau = mean(v),
        ecart_type = sd(v),
        amplitude = max(v) - min(v),
        rapport_amp_niv = (max(v) - min(v)) / mean(v)
      )
    }
  )
  stats_annuelles <- do.call(data.frame, stats_annuelles)
  cat("\nPreuve 1 - Niveau, ecart-type et amplitude par annee :\n")
  print(stats_annuelles)

  # Preuve 2 : Estimateurs de lambda (sans et avec saisonnalite)
  bc_simple <- boxcox(
    traffic_corrige ~ 1,
    data = serie_p2,
    lambda = seq(-1, 5, by = 0.05),
    plotit = FALSE
  )
  lambda_simple <- bc_simple$x[which.max(bc_simple$y)]
  seuil_simple  <- max(bc_simple$y) - qchisq(0.95, 1) / 2
  ic_simple     <- range(bc_simple$x[bc_simple$y > seuil_simple])

  bc_saison <- boxcox(
    traffic_corrige ~ jour_semaine,
    data = serie_p2,
    lambda = seq(-1, 5, by = 0.05),
    plotit = FALSE
  )
  lambda_saison <- bc_saison$x[which.max(bc_saison$y)]
  seuil_saison  <- max(bc_saison$y) - qchisq(0.95, 1) / 2
  ic_saison     <- range(bc_saison$x[bc_saison$y > seuil_saison])

  lambda_loglik   <- BoxCox.lambda(x_ts, method = "loglik")
  lambda_guerrero <- BoxCox.lambda(x_ts)

  cat("\nPreuve 2 - Valeurs de lambda :\n")
  cat(
    "  MASS::boxcox (x ~ 1)            : lambda =",
    round(lambda_simple, 2),
    "| IC 95% = [",
    round(ic_simple[1], 2), ";", round(ic_simple[2], 2), "]\n"
  )
  cat(
    "  MASS::boxcox (x ~ jour_semaine) : lambda =",
    round(lambda_saison, 2),
    "| IC 95% = [",
    round(ic_saison[1], 2), ";", round(ic_saison[2], 2), "]\n"
  )
  cat("  BoxCox.lambda (method='loglik') :", round(lambda_loglik, 3), "\n")
  cat("  BoxCox.lambda (Guerrero)        :", round(lambda_guerrero, 3), "\n")

  # Preuve 3 : Dispersion des residus LOESS vs niveau estime
  valeurs_estimees <- fitted(modele_loess)
  residus_loess    <- residuals(modele_loess)

  save_png("07_boxcox_et_stabilite_variance.png", function() {
    par(mfrow = c(2, 2))
    plot(
      x_ts,
      col = "steelblue",
      ylab = "Trafic",
      main = "(a) Serie brute Xt"
    )
    plot(
      log(x_ts),
      col = "darkgreen",
      ylab = "ln(Trafic)",
      main = "(b) Serie en logarithme ln(Xt)"
    )
    boxcox(
      traffic_corrige ~ jour_semaine,
      data = serie_p2,
      lambda = seq(-1, 5, by = 0.05),
      main = "(c) Box-Cox conditionnel au jour de semaine"
    )
    abline(v = 1, col = "blue", lty = 2)
    plot(
      valeurs_estimees,
      abs(residus_loess),
      pch = 16,
      cex = 0.55,
      col = rgb(0.2, 0.2, 0.2, 0.45),
      xlab = "Niveau estime (LOESS)",
      ylab = "|Residus|",
      main = "(d) Dispersion des residus selon le niveau"
    )
    lines(lowess(valeurs_estimees, abs(residus_loess)), col = "red", lwd = 2)
  }, width = 1250, height = 850)

  # ----------------------------------------------------------
  # 6. EFFET DES JOURS FERIES CONTROLE PAR JOUR DE SEMAINE (§3.2)
  # ----------------------------------------------------------
  cat("\n============================================================\n")
  cat("5. EFFET DES JOURS FERIES CONTROLE PAR LE JOUR DE SEMAINE\n")
  cat("============================================================\n")

  modele_feries <- lm(
    traffic_corrige ~ ferie + jour_semaine,
    data = serie_p2
  )
  print(summary(modele_feries))

  effet_ferie <- coef(modele_feries)["ferieFerie"]
  moy_lundi   <- coef(modele_feries)["(Intercept)"]
  cat("\nInterpretation :\n")
  cat(
    "  Variation moyenne un jour ferie :",
    round(effet_ferie, 0),
    "vehicules/jour\n"
  )
  cat(
    "  Soit environ",
    round(100 * effet_ferie / moy_lundi, 1),
    "% par rapport a un lundi non ferie.\n"
  )
  cat(
    "  (Rappel §3.2 p. 29 : des residus autocorreles",
    "rendent les ecarts-types trop optimistes.)\n"
  )

  # Modele complementaire incluant aussi la neige
  modele_feries_neige <- lm(
    traffic_corrige ~ ferie + neige + jour_semaine,
    data = serie_p2
  )
  cat("\nModele complementaire avec neige :\n")
  print(summary(modele_feries_neige))

  save_png("08_acf_residus_modele_feries.png", function() {
    acf(
      as.numeric(residuals(modele_feries)),
      lag.max = 28,
      main = "ACF des residus : lm(traffic_corrige ~ ferie + jour_semaine)"
    )
  })

  # ----------------------------------------------------------
  # 7. SAUVEGARDE DES DONNEES ENRICHIES POUR LA PHASE 3
  # ----------------------------------------------------------
  write.csv(
    serie_p2,
    file.path(analysed_dir, "serie_phase2_enrichie.csv"),
    row.names = FALSE
  )
  saveRDS(
    serie_p2,
    file.path(analysed_dir, "serie_phase2_enrichie.rds")
  )
  saveRDS(
    x_ts,
    file.path(analysed_dir, "serie_phase2_ts.rds")
  )
  write.csv(
    moyennes_mensuelles,
    file.path(analysed_dir, "moyennes_mensuelles.csv"),
    row.names = FALSE
  )
  write.csv(
    stats_annuelles,
    file.path(analysed_dir, "stats_annuelles_variance.csv"),
    row.names = FALSE
  )

}, finally = {
  while (sink.number() > 0) sink()
  graphics.off()
})

cat("Phase 2 terminee avec succes.\n")
cat("- Figures (8 PNG) :", fig_dir, "\n")
cat("- Donnees Phase 2 :", analysed_dir, "\n")
cat("- Rapport Phase 2 :", rapport_path, "\n")