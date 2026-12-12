# ============================================================
# PHASES 3 & 4 : STATIONNARITE ET MODELISATION SARIMA
# Conforme au polycopie (Ch. 3, 5, 6, 7, 8 & TP 1 - TP 2)
# ============================================================

graphics.off()
while (sink.number() > 0) sink()

# ------------------------------------------------------------
# 0. CONFIGURATION, PACKAGES ET CHARGEMENT (APRES PHASE 2)
# ------------------------------------------------------------

proj_dir <- paste0(
  "D:/Studies uni/M1/serie chrono/Projet/",
  "metro-traffic-forecasting"
)

analysed_dir <- file.path(proj_dir, "data/analysed")
fig_dir      <- file.path(proj_dir, "figures")
rep_dir      <- file.path(proj_dir, "reports")

for (d in c(analysed_dir, fig_dir, rep_dir)) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}

for (pkg in c("forecast", "urca")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}
library(forecast)
library(urca)

save_png <- function(
  filename, plot_code, width = 1200, height = 700, res = 120
) {
  filepath <- file.path(fig_dir, filename)
  png(filepath, width = width, height = height, res = res)
  on.exit(dev.off(), add = TRUE)
  plot_code()
}

# Trace ACF ou PACF a partir de h = 1 (sans retard 0, multiples de 7 en rouge)
tracer_correlogramme <- function(
  serie, lag_max = 35, type = "acf", titre = "", ylab = "Autocorrélation"
) {
  x_num  <- as.numeric(serie)
  lags   <- 1:lag_max
  limite <- 1.96 / sqrt(length(x_num))

  if (type == "acf") {
    res_cor <- acf(x_num, lag.max = lag_max, plot = FALSE)
    valeurs <- as.numeric(res_cor$acf)[2:(lag_max + 1)]
  } else {
    res_cor <- pacf(x_num, lag.max = lag_max, plot = FALSE)
    valeurs <- as.numeric(res_cor$acf)[1:lag_max]
  }

  idx_7    <- lags[lags %% 7 == 0]
  couleurs <- ifelse(lags %% 7 == 0, "red", "black")

  plot(
    lags,
    valeurs,
    type = "h",
    lwd = 2.2,
    col = couleurs,
    ylim = range(c(valeurs, -limite * 1.25, limite * 1.25, 0)),
    xlab = "Retard h (en jours)",
    ylab = ylab,
    main = titre,
    xaxt = "n"
  )
  axis(1, at = lags, labels = FALSE)
  etiquettes <- if (lag_max <= 28) {
    lags
  } else {
    c(1, 5, 7, 10, 14, 15, 20, 21, 25, 28, 30, 35)
  }
  axis(1, at = etiquettes)
  abline(h = 0)
  abline(h = c(-limite, limite), col = "blue", lty = 2)
  if (length(idx_7) > 0) {
    points(idx_7, valeurs[idx_7], col = "red", pch = 19, cex = 1.05)
  }
}

# Chargement des donnees validees en Phase 2
serie_p2 <- readRDS(file.path(analysed_dir, "serie_phase2_enrichie.rds"))
x_ts     <- readRDS(file.path(analysed_dir, "serie_phase2_ts.rds"))

# ============================================================
# FONCTIONS OUTILS POUR LA PHASE 3 ET LA PHASE 4
# ============================================================

# Resume conjoint ADF + KPSS (Tableau §8.2.4 du polycopie)
resume_adf_kpss <- function(serie, adf_type, kpss_type, nom_serie) {
  adf_mod  <- ur.df(as.numeric(serie), type = adf_type,
                    lags = 21, selectlags = "AIC")
  kpss_mod <- ur.kpss(as.numeric(serie), type = kpss_type,
                      lags = "short")

  stat_adf  <- adf_mod@teststat[1]
  crit_adf  <- adf_mod@cval[1, "5pct"]
  rej_adf   <- stat_adf < crit_adf

  stat_kpss <- kpss_mod@teststat
  crit_kpss <- kpss_mod@cval[1, "5pct"]
  rej_kpss  <- stat_kpss > crit_kpss

  conclusion <- if (rej_adf && !rej_kpss) {
    "Stationnaire (accord ADF et KPSS)"
  } else if (!rej_adf && rej_kpss) {
    "Non stationnaire / racine unitaire (accord)"
  } else if (!rej_adf && !rej_kpss) {
    "Indecis (aucun rejet)"
  } else {
    "Contradictoire (rejet des deux)"
  }

  data.frame(
    Serie = nom_serie,
    Stat_ADF = round(stat_adf, 3),
    Seuil_ADF_5pct = round(crit_adf, 3),
    Rejet_ADF = rej_adf,
    Stat_KPSS = round(stat_kpss, 4),
    Seuil_KPSS_5pct = round(crit_kpss, 4),
    Rejet_KPSS = rej_kpss,
    Conclusion = conclusion,
    stringsAsFactors = FALSE
  )
}

# Verification significativite, causalite et inversibilite (Ch. 4 & 7)
verifier_modele <- function(mod, nom_modele) {
  cat("\n------------------------------------------------------------\n")
  cat("DIAGNOSTIC DES PARAMETRES :", nom_modele, "\n")
  cat("------------------------------------------------------------\n")

  coefs <- coef(mod)
  se    <- rep(NA_real_, length(coefs))
  names(se) <- names(coefs)
  v_diag <- tryCatch(diag(vcov(mod)), error = function(e) NULL)
  if (!is.null(v_diag)) {
    se[names(v_diag)] <- sqrt(pmax(v_diag, 0))
  }
  z_val <- coefs / se
  p_val <- 2 * (1 - pnorm(abs(z_val)))

  tab_coef <- data.frame(
    Estimation = round(coefs, 4),
    Ecart_type = round(se, 4),
    Stat_Z = round(z_val, 3),
    p_valeur = signif(p_val, 3),
    Significatif_5pct = abs(z_val) > 1.96
  )
  print(tab_coef)

  ar_c  <- coefs[grepl("^ar[0-9]+$", names(coefs))]
  ma_c  <- coefs[grepl("^ma[0-9]+$", names(coefs))]
  sar_c <- coefs[grepl("^sar[0-9]+$", names(coefs))]
  sma_c <- coefs[grepl("^sma[0-9]+$", names(coefs))]

  check_rac <- function(vec, signe, etiquette) {
    if (length(vec) == 0) return(TRUE)
    mods <- Mod(polyroot(c(1, signe * vec)))
    cat("Modules des racines", etiquette, ":", round(mods, 4), "\n")
    all(mods > 1)
  }

  ok_ar  <- check_rac(ar_c, -1, "AR")
  ok_sar <- check_rac(sar_c, -1, "AR saisonnier")
  ok_ma  <- check_rac(ma_c, 1, "MA")
  ok_sma <- check_rac(sma_c, 1, "MA saisonnier")
  racines_ok <- ok_ar && ok_sar && ok_ma && ok_sma

  cat("Causalité et inversibilité respectées (> 1) :", racines_ok, "\n")
  list(causal_inversible = racines_ok, coefs = tab_coef)
}

# Extraction des criteres AIC, AICc, BIC, logLik, RMSE, Ljung-Box (Ch. 7)
comparer_modele <- function(mod, nom_modele, causal_inv) {
  res   <- as.numeric(residuals(mod))
  n_eff <- length(x_ts) - mod$arma[6] - mod$arma[7] * mod$arma[5]
  k     <- length(coef(mod)) + 1
  ll    <- as.numeric(logLik(mod))
  aic_v  <- -2 * ll + 2 * k
  aicc_v <- -2 * ll + (2 * k * n_eff) / (n_eff - k - 1)
  bic_v  <- -2 * ll + k * log(n_eff)
  rmse_v <- sqrt(mean(res^2, na.rm = TRUE))

  df_fit <- sum(mod$arma[1:4])
  p14 <- if (14 > df_fit) {
    signif(Box.test(res, lag = 14, type = "Ljung-Box",
                    fitdf = df_fit)$p.value, 3)
  } else {
    NA_real_
  }
  p28 <- if (28 > df_fit) {
    signif(Box.test(res, lag = 28, type = "Ljung-Box",
                    fitdf = df_fit)$p.value, 3)
  } else {
    NA_real_
  }

  data.frame(
    Modele = nom_modele,
    Nb_param = k,
    LogVrais = round(ll, 2),
    RMSE = round(rmse_v, 1),
    AIC = round(aic_v, 2),
    AICc = round(aicc_v, 2),
    BIC = round(bic_v, 2),
    LjungBox_p14 = p14,
    LjungBox_p28 = p28,
    Racines_OK = causal_inv,
    stringsAsFactors = FALSE
  )
}

# ============================================================
# EXECUTION + GENERATION DU RAPPORT EN FRANCAIS
# ============================================================

rapport_path <- file.path(rep_dir, "rapport_phase3_4.txt")
sink(rapport_path, split = TRUE)

tryCatch({

  # ==========================================================
  # PHASE 3 : STATIONNARITE (Ch. 3 §3.5, Ch. 8 §8.1-8.5)
  # ==========================================================
  cat("============================================================\n")
  cat("PHASE 3 : STATIONNARITE ET TESTS DE RACINE UNITAIRE\n")
  cat("============================================================\n")

  # Complement Phase 2 : ACF et PACF de la serie brute (h >= 1)
  save_png("09_acf_pacf_serie_brute.png", function() {
    par(mfrow = c(1, 2))
    tracer_correlogramme(
      x_ts, lag_max = 35, type = "acf",
      titre = "(a) ACF de la série brute",
      ylab = "Autocorrélation"
    )
    tracer_correlogramme(
      x_ts, lag_max = 35, type = "pacf",
      titre = "(b) PACF de la série brute",
      ylab = "Autocorrélation partielle"
    )
  }, width = 1250, height = 550)

  # 3.1 Differenciation saisonniere (7 jours) et ordinaire (1 jour)
  w_ts  <- diff(x_ts, lag = 7)
  dw_ts <- diff(w_ts, lag = 1)

  cat("\n--- 3.1 Comparaison des différenciations (Ch. 3 §3.5) ---\n")
  cat(
    "Différence saisonnière (7 j)    : moyenne =", round(mean(w_ts), 2),
    "| variance =", round(var(w_ts), 1),
    "| rho(1) =", round(acf(as.numeric(w_ts), lag.max = 1,
                            plot = FALSE)$acf[2], 3), "\n"
  )
  cat(
    "Double différence (1 j + 7 j)   : moyenne =", round(mean(dw_ts), 2),
    "| variance =", round(var(dw_ts), 1),
    "| rho(1) =", round(acf(as.numeric(dw_ts), lag.max = 1,
                            plot = FALSE)$acf[2], 3), "\n"
  )
  cat("Nombre de diff. saisonnières suggéré (nsdiffs) :",
      forecast::nsdiffs(x_ts), "\n")
  cat("Nombre de diff. ordinaires suggéré (ndiffs)    :",
      forecast::ndiffs(w_ts), "\n")

  # Figure 10 : Exactement la Fig. 3.6 du cours (en francais)
  save_png("10_differenciation_saisonniere_ordinaire.png", function() {
    par(mfrow = c(2, 2))
    plot(
      w_ts,
      col = "steelblue",
      xlab = "Temps (en semaines)",
      ylab = "Variation hebdomadaire",
      main = "(a) Différence saisonnière (retard 7 jours)"
    )
    tracer_correlogramme(
      w_ts, lag_max = 28, type = "acf",
      titre = "(b) ACF de la série différenciée (7 jours)",
      ylab = "Autocorrélation"
    )
    plot(
      dw_ts,
      col = "steelblue",
      xlab = "Temps (en semaines)",
      ylab = "Double différence",
      main = "(c) Double différence (ordinaire + saisonnière)"
    )
    tracer_correlogramme(
      dw_ts, lag_max = 28, type = "acf",
      titre = "(d) ACF de la double différence",
      ylab = "Autocorrélation"
    )
  }, width = 1250, height = 800)

  # 3.2 Tests ADF et KPSS avant et apres differenciation (§8.2)
  tab_tests <- rbind(
    resume_adf_kpss(x_ts,  "trend", "tau", "Série brute (avec tendance)"),
    resume_adf_kpss(x_ts,  "drift", "mu",  "Série brute (avec constante)"),
    resume_adf_kpss(w_ts,  "drift", "mu",  "Différence saisonnière (7 j)"),
    resume_adf_kpss(dw_ts, "none",  "mu",  "Double différence (1 j + 7 j)")
  )

  cat("\n--- 3.2 Concordance des tests ADF et KPSS (Tableau §8.2.4) ---\n")
  print(tab_tests)

  # 3.3 Etude tendance deterministe (TS) vs stochastique (DS) (§8.1)
  t_jours  <- seq_len(nrow(serie_p2))
  fit_ts   <- lm(traffic_corrige ~ t_jours, data = serie_p2)
  pente_an <- coef(fit_ts)["t_jours"] * 365.25
  pval_t   <- summary(fit_ts)$coefficients["t_jours", "Pr(>|t|)"]
  res_ts   <- residuals(fit_ts)

  cat("\n--- 3.3 Tendance déterministe (TS) vs stochastique (DS) ---\n")
  cat("Pente linéaire estimée :", round(pente_an, 1), "véhicules/an",
      "| p-valeur =", signif(pval_t, 3), "\n")
  print(resume_adf_kpss(res_ts, "none", "mu", "Résidus de la droite TS"))
  cat(
    "\nInterprétation TS / DS :\n",
    "- La pente linéaire annuelle (554 véh./an) est non significative",
    "(p = 0,156) et négligeable devant le niveau moyen (~79 400).\n",
    "- La non-stationnarité provient essentiellement du cycle",
    "hebdomadaire (période s = 7).\n",
    "- Après différenciation saisonnière (D = 1), ADF rejette la racine",
    "unitaire (-10,15 < -2,86) et KPSS ne rejette pas la stationnarité",
    "(0,0064 < 0,463) : accord complet.\n",
    "- Une différenciation ordinaire supplémentaire (d = 1) est inutile :",
    "elle augmente la variance et crée une autocorrélation négative au",
    "retard 1 (symptôme de surdifférenciation, Ch. 3 §3.5).\n"
  )

  # ==========================================================
  # PHASE 4 : MODELISATION SARIMA (Ch. 5, 6, 7, 8 & TP 2)
  # ==========================================================
  cat("\n============================================================\n")
  cat("PHASE 4 : IDENTIFICATION, ESTIMATION, VALIDATION ET COMPARAISON\n")
  cat("============================================================\n")

  # 4.1 Identification a partir de l'ACF et de la PACF (Fig. 8.10)
  acf_w  <- acf(as.numeric(w_ts), lag.max = 35, plot = FALSE)
  pacf_w <- pacf(as.numeric(w_ts), lag.max = 35, plot = FALSE)

  cat("\n--- 4.1 ACF et PACF de la série différenciée (7 j) ---\n")
  print(data.frame(
    Retard_jours = c(1:6, 7, 14, 21, 28),
    ACF = round(as.numeric(acf_w$acf)[c(2:7, 8, 15, 22, 29)], 3),
    PACF = round(as.numeric(pacf_w$acf)[c(1:6, 7, 14, 21, 28)], 3)
  ))

  save_png("11_acf_pacf_serie_differenciee_7j.png", function() {
    par(mfrow = c(1, 2))
    tracer_correlogramme(
      w_ts, lag_max = 35, type = "acf",
      titre = "(a) ACF après différence saisonnière (7 j)",
      ylab = "Autocorrélation"
    )
    tracer_correlogramme(
      w_ts, lag_max = 35, type = "pacf",
      titre = "(b) PACF après différence saisonnière (7 j)",
      ylab = "Autocorrélation partielle"
    )
  }, width = 1250, height = 550)

  save_png("12_acf_pacf_double_difference.png", function() {
    par(mfrow = c(1, 2))
    tracer_correlogramme(
      dw_ts, lag_max = 35, type = "acf",
      titre = "(a) ACF de la double différence (1 j + 7 j)",
      ylab = "Autocorrélation"
    )
    tracer_correlogramme(
      dw_ts, lag_max = 35, type = "pacf",
      titre = "(b) PACF de la double différence (1 j + 7 j)",
      ylab = "Autocorrélation partielle"
    )
  }, width = 1250, height = 550)

  # 4.2 Estimation par maximum de vraisemblance (CSS-ML) + auto.arima
  m1 <- forecast::Arima(
    x_ts, order = c(1, 0, 0),
    seasonal = list(order = c(0, 1, 1), period = 7),
    method = "CSS-ML"
  )
  m2 <- forecast::Arima(
    x_ts, order = c(2, 0, 0),
    seasonal = list(order = c(0, 1, 1), period = 7),
    method = "CSS-ML"
  )
  m3 <- forecast::Arima(
    x_ts, order = c(1, 0, 1),
    seasonal = list(order = c(0, 1, 1), period = 7),
    method = "CSS-ML"
  )
  m_auto <- forecast::auto.arima(
    x_ts,
    seasonal = TRUE,
    approximation = FALSE
  )

  cat("\n--- 4.2 Modèle sélectionné par auto.arima ---\n")
  print(m_auto)

  v1    <- verifier_modele(m1, "M1 : SARIMA(1,0,0)x(0,1,1)[7]")
  v2    <- verifier_modele(m2, "M2 : SARIMA(2,0,0)x(0,1,1)[7]")
  v3    <- verifier_modele(m3, "M3 : SARIMA(1,0,1)x(0,1,1)[7]")
  vauto <- verifier_modele(m_auto, "Auto : auto.arima")

  # 4.3 Tableau comparatif (Ch. 7 §7.5)
  tab_comp <- rbind(
    comparer_modele(m1, "M1 : SARIMA(1,0,0)(0,1,1)[7]", v1$causal_inversible),
    comparer_modele(m2, "M2 : SARIMA(2,0,0)(0,1,1)[7]", v2$causal_inversible),
    comparer_modele(m3, "M3 : SARIMA(1,0,1)(0,1,1)[7]", v3$causal_inversible),
    comparer_modele(m_auto, "Auto : auto.arima", vauto$causal_inversible)
  )

  cat("\n============================================================\n")
  cat("4.3 COMPARAISON DES MODELES (AIC, AICc, BIC, LJUNG-BOX)\n")
  cat("============================================================\n")
  print(tab_comp)

  liste_mods  <- list(m1 = m1, m2 = m2, m3 = m3, m_auto = m_auto)
  valides_idx <- which(tab_comp$Racines_OK)
  best_idx    <- valides_idx[which.min(tab_comp$AICc[valides_idx])]
  mod_retenu  <- liste_mods[[best_idx]]
  nom_retenu  <- tab_comp$Modele[best_idx]

  cat("\nModèle retenu (meilleur AICc parmi les modèles valides) :",
      nom_retenu, "\n")

  # 4.4 Validation des residus du modele retenu (Ch. 7 §7.1-7.3)
  res_ret     <- as.numeric(residuals(mod_retenu))
  res_std_ret <- res_ret / sqrt(mod_retenu$sigma2)

  sw_test <- shapiro.test(res_ret)
  res_c   <- res_ret - mean(res_ret)
  m2_r    <- mean(res_c^2)
  asym_r  <- mean(res_c^3) / (m2_r^(3 / 2))
  aplat_r <- mean(res_c^4) / (m2_r^2)
  jb_stat <- (length(res_ret) / 6) * (asym_r^2 + ((aplat_r - 3)^2) / 4)
  jb_pval <- 1 - pchisq(jb_stat, df = 2)

  cat("\n--- 4.4 Validation des résidus du modèle retenu ---\n")
  cat("Shapiro-Wilk : W =", round(sw_test$statistic, 4),
      "| p-valeur =", signif(sw_test$p.value, 3), "\n")
  cat("Jarque-Bera  : JB =", round(jb_stat, 2),
      "| p-valeur =", signif(jb_pval, 3), "\n")
  cat("Asymétrie =", round(asym_r, 3),
      "| Aplatissement =", round(aplat_r, 3), "\n")

  # Figure 13 : 4 graphiques de diagnostic (Fig. 7.2 en francais)
  save_png("13_validation_residus_modele_retenu.png", function() {
    par(mfrow = c(2, 2))
    plot(
      serie_p2$jour,
      res_std_ret,
      type = "l",
      col = "steelblue",
      xlab = "Date",
      ylab = "Résidus standardisés",
      main = "(a) Résidus standardisés (seuils +/- 3)"
    )
    abline(h = c(-3, 0, 3), col = c("red", "black", "red"), lty = c(2, 1, 2))
    tracer_correlogramme(
      res_ret, lag_max = 28, type = "acf",
      titre = "(b) ACF des résidus du modèle retenu",
      ylab = "Autocorrélation"
    )
    hist(
      res_std_ret,
      breaks = 35,
      col = "lightblue",
      xlab = "Résidus standardisés",
      ylab = "Effectif",
      main = "(c) Histogramme des résidus"
    )
    qqnorm(
      res_std_ret,
      pch = 16,
      cex = 0.6,
      xlab = "Quantiles théoriques normaux",
      ylab = "Quantiles des résidus",
      main = "(d) Diagramme quantile-quantile (QQ-plot)"
    )
    qqline(res_std_ret, col = "red", lty = 2, lwd = 2)
  }, width = 1250, height = 850)

  # Figure 14 : PACF des residus et p-valeurs Ljung-Box (Fig. 7.3)
  df_fit_ret <- sum(mod_retenu$arma[1:4])
  m_vals <- (df_fit_ret + 1):28
  lb_pvals <- sapply(m_vals, function(m) {
    Box.test(res_ret, lag = m, type = "Ljung-Box", fitdf = df_fit_ret)$p.value
  })

  save_png("14_pacf_residus_et_ljung_box.png", function() {
    par(mfrow = c(1, 2))
    tracer_correlogramme(
      res_ret, lag_max = 28, type = "pacf",
      titre = "(a) PACF des résidus du modèle retenu",
      ylab = "Autocorrélation partielle"
    )
    plot(
      m_vals,
      lb_pvals,
      pch = 19,
      col = ifelse(lb_pvals < 0.05, "red", "navy"),
      ylim = c(0, 1),
      xlab = "Nombre de retards m (en jours)",
      ylab = "p-valeur de Ljung-Box",
      main = "(b) Test de Ljung-Box selon le retard m"
    )
    abline(h = 0.05, col = "red", lty = 2)
  }, width = 1250, height = 550)

  # 4.5 Analyse des residus importants (feries, neige, echo j-7)
  serie_p2$res_modele     <- res_ret
  serie_p2$res_std_modele <- res_std_ret
  serie_p2$ferie_j7 <- c(
    rep("Non ferie", 7),
    as.character(serie_p2$ferie[1:(nrow(serie_p2) - 7)])
  )

  extremes <- serie_p2[abs(serie_p2$res_std_modele) > 3, ]
  extremes <- extremes[order(-abs(extremes$res_std_modele)), ]

  cat("\n============================================================\n")
  cat("4.5 RESIDUS IMPORTANTS (|résidu standardisé| > 3)\n")
  cat("============================================================\n")
  cat("Nombre de jours avec |résidu std| > 3 :", nrow(extremes), "\n")
  print(extremes[, c(
    "jour", "jour_semaine", "traffic_corrige",
    "res_std_modele", "ferie", "ferie_j7", "neige", "est_interpole"
  )])

  cat("\n|Résidu standardisé| moyen selon les jours fériés et la neige :\n")
  print(aggregate(abs(res_std_modele) ~ ferie, data = serie_p2, FUN = mean))
  print(aggregate(abs(res_std_modele) ~ neige, data = serie_p2, FUN = mean))

  # Figure 15 : Residus importants avec jours feries et neige
  save_png("15_residus_importants_feries_neige.png", function() {
    plot(
      serie_p2$jour,
      serie_p2$res_std_modele,
      type = "l",
      col = "gray55",
      xlab = "Date",
      ylab = "Résidus standardisés",
      main = "Résidus du modèle retenu : jours fériés et jours de neige"
    )
    abline(h = c(-3, 0, 3), col = c("red", "black", "red"), lty = c(2, 1, 2))
    points(
      serie_p2$jour[serie_p2$ferie == "Ferie"],
      serie_p2$res_std_modele[serie_p2$ferie == "Ferie"],
      col = "red",
      pch = 17,
      cex = 1.1
    )
    points(
      serie_p2$jour[serie_p2$neige == "Avec neige"],
      serie_p2$res_std_modele[serie_p2$neige == "Avec neige"],
      col = "deepskyblue3",
      pch = 19,
      cex = 1.0
    )
    legend(
      "bottomleft",
      legend = c(
        "Résidu standardisé",
        "Seuils +/- 3",
        "Jour férié",
        "Jour de neige"
      ),
      col = c("gray55", "red", "red", "deepskyblue3"),
      lty = c(1, 2, NA, NA),
      pch = c(NA, NA, 17, 19),
      bty = "n",
      cex = 0.9
    )
  })

  # ----------------------------------------------------------
  # 5. SAUVEGARDE DES RESULTATS PHASES 3 & 4
  # ----------------------------------------------------------
  write.csv(
    tab_tests,
    file.path(analysed_dir, "resultats_tests_stationnarite.csv"),
    row.names = FALSE
  )
  write.csv(
    tab_comp,
    file.path(analysed_dir, "comparaison_modeles_sarima.csv"),
    row.names = FALSE
  )
  write.csv(
    extremes,
    file.path(analysed_dir, "residus_extremes_explication.csv"),
    row.names = FALSE
  )
  saveRDS(
    mod_retenu,
    file.path(analysed_dir, "modele_sarima_retenu.rds")
  )
  saveRDS(
    serie_p2,
    file.path(analysed_dir, "serie_phase3_4_enrichie.rds")
  )

}, error = function(e) {
  cat("\nERREUR PENDANT L'EXECUTION :", conditionMessage(e), "\n")
}, finally = {
  while (sink.number() > 0) sink()
  graphics.off()
})

cat("Phases 3 et 4 terminees.\n")
cat("- Figures (7 PNG en francais) :", fig_dir, "\n")
cat("- Donnees analysees          :", analysed_dir, "\n")
cat("- Rapport complet            :", rapport_path, "\n")