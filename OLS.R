
########################

#Conduct OLS to confirm interaction effects as reported in section 3.3. Interaction of mediator variables

#######################

###
#Interaction median age, uhc 
###

df_complete_all %>%
  {lm(scale(excess_mort) ~ scale(median_age) + scale(uhc) + (scale(median_age)*scale(uhc)), .)} %>%   
  summary()

# interaction between median age and uhc is significant on 1% level
# beta of median_age*uhc = -15.426. 
# for each one-unit increase in uhc, the effect (slope) of median age on mortality decreases by 15 units.
# In other words, the relationship between median age and mortality becomes weaker as uhc increases,
# and the effect of uhc becomes more negative (higher negative impact) as age increases.

###
#Interaction median age, vacc
###

df_complete_all %>%
  {lm(scale(excess_mort) ~ scale(median_age) + scale(vacc) + (scale(median_age)*scale(vacc)), .)} %>%   
  summary()


###
#Interaction age 65 and above, uhc
###

df_complete_all %>%
  {lm(scale(excess_mort) ~ scale(age_65plus) + scale(uhc) + (scale(age_65plus)*scale(uhc)), .)} %>%   
  summary()


####################################
#Interaction age 65 and above, vacc
####################################

#run OLS
model_4 <- df_complete_all %>%
  {lm(scale(excess_mort) ~ scale(age_65plus) + scale(vacc) + (scale(age_65plus)*scale(vacc)), .)}
summary(model_4)

#put together observed, estimates and residuals per country
estimate_residuals_model4 <- data.frame(
  iso_3c   = df_complete_all$iso3c,
  observed = scale(df_complete_all$excess_mort),
  estimate = fitted(model_4),
  residual = residuals(model_4)
)

# plot estimates of model 4
world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
world <- world %>%
  mutate(iso_a3 = case_when(
    iso_a2_eh == "FR" ~ "FRA",
    iso_a2_eh == "NO" ~ "NOR",
    TRUE ~ iso_a3
  ))

map_data_model4 <- world %>%
  left_join(estimate_residuals_model4, by = c("iso_a3" = "iso_3c")) %>%
  filter(region_un != "Antarctica")

p_model4_estimate <- ggplot(data = map_data_model4) +
  geom_sf(aes(fill = estimate), color = "grey45", linewidth = 0.15) +
  scale_fill_gradient2(
    low = "#2166ac", mid = "#ebf5fb", high = "#b2182b",
    midpoint = 0, na.value = "white",
    name = "Estimate\n(z-score)"
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 11),
    plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.margin = margin(5, 5, 5, 5, "pt")
  )

# plot observed excess mortality
  
p_observed <- ggplot(data = map_data_model4) +
    geom_sf(aes(fill = observed), color = "grey45", linewidth = 0.15) +
    scale_fill_gradient2(
      low = "#2166ac", mid = "#ebf5fb", high = "#b2182b",
      midpoint = 0, na.value = "white",
      name = "Observed\n(z-score)"
    ) +
    theme_void() +
    theme(
      legend.position = "right",
      legend.text = element_text(size = 11),
      plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
      plot.margin = margin(5, 5, 5, 5, "pt")
    ) 

p_residual <- ggplot(data = map_data_model4) +
  geom_sf(aes(fill = residual), color = "grey45", linewidth = 0.15) +
  scale_fill_gradient2(
    low = "#2166ac", mid = "#ebf5fb", high = "#b2182b",
    midpoint = 0, na.value = "white",
    name = "Residual\n(z-score)",
    breaks = c(-1, 0, 1),
    labels = c("-1 (Overestimate)", "0", "1 (Underestimate)")
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 11),
    plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.margin = margin(5, 5, 5, 5, "pt")
  )


wrap_plots(p_model4_estimate, p_observed, p_residual, ncol = 1) &
    theme(
      legend.position = "right",
      legend.text = element_text(size = 11),
      plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
      plot.margin = margin(5, 5, 5, 5, "pt")
    )

# ==============================================================================
# Mobilitätskennzahlen pro Land und Erweiterung des Vulnerabilitätsmodells
#
# 1. Mobilität: Google Community Mobility Reports (gewählte Kategorie, nationale Werte)
#    für die Länder in df_complete_all einlesen und als zentriertes 7-Tage-Mittel glätten.
# 2. UV-Index: NASA POWER (All-Sky-UV an der Hauptstadt) laden bzw. aus der RDS-Datei lesen,
#    über 31 Tage glätten (Saison statt Wetter) und pro Land um den eigenen Mittelwert zentrieren.
# 3. Stringency: OxCGRT-Stringency-Index (national) einlesen.
# 4. Saisonbereinigung ab start_datum (Standard 01.04.2020):
#    mobil_7d = Länderniveau + b * Stringency + c * uv_c (gemeinsam über alle Länder),
#    danach den üblichen Jahresgang abziehen: mobil_norm = mobil_7d - c * uv_c.
#    Die Glättungen aus Schritt 1 und 2 nutzen die Tage davor nur als Nachbarwerte.
# 5. Zerlegung pro Land: mobil_norm = linearer Trend + s * uv_c + Rest.
#    Der Rest wird mit einem zentrierten 31-Tage-Mittel geglättet (rest_31).
#    saison_anpassung = s            (> 0: im Winter stärker reduziert als im Sommer)
#    stop_and_go_mad  = mad(rest_31) (robuste Variabilität des geglätteten Rests)
# 6. Die beiden Kennzahlen als neue Spalten an df_complete_all anhängen
#    (Länder ohne Mobilitätsdaten erhalten NA).
# 7. Vulnerabilitätsmodell erweitern: standardisierte Übersterblichkeit ~ Alter 65+,
#    Impfquote, deren Interaktion, stop_and_go_mad und saison_anpassung (alle standardisiert).
#    Das Modell rechnet nur mit den Ländern, für die Mobilitätsdaten vorliegen.
# 8. Geglätteten Rest (rest_31) über die Zeit für ausgewählte Länder der Gruppen A und B plotten.
# ==============================================================================


berechne_mobilitaetskennzahlen <- function(
    iso3_list,
    mob_datei    = file.path("data_raw", "mobility", "Global_Mobility_Report (2).csv"),
    mob_spalte   = "retail_and_recreation_percent_change_from_baseline",
    oxcgrt_datei = file.path("data_raw", "stringency", "OxCGRT_compact_national_v1.csv"),
    uv_datei     = file.path("data_raw", "uv", "uv_panel_data.rds"),
    start_datum  = as.Date("2020-04-01"),
    rueckgabe    = c("kennzahlen", "rest")
) {
  rueckgabe <- match.arg(rueckgabe)
  
  # 1. Mobilität (7-Tage-Mittel) ---------------------------------------------
  mob <- read_csv(
    mob_datei,
    col_types  = cols(.default = col_character()),
    col_select = c(country_region_code, sub_region_1, sub_region_2, metro_area, date,
                   all_of(mob_spalte)),
    na = c("")
  ) %>%
    filter(is.na(sub_region_1), is.na(sub_region_2), is.na(metro_area)) %>%
    mutate(
      iso3c = countrycode(country_region_code, origin = "iso2c", destination = "iso3c", warn = FALSE),
      date  = as.Date(date),
      mobil = as.numeric(.data[[mob_spalte]])
    ) %>%
    filter(iso3c %in% iso3_list) %>%
    select(iso3c, date, mobil) %>%
    arrange(iso3c, date) %>%
    group_by(iso3c) %>%
    mutate(mobil_7d = as.numeric(stats::filter(mobil, rep(1 / 7, 7), sides = 2))) %>%
    ungroup()
  
  # 2. UV: laden (aus Datei, falls vorhanden), glätten, zentrieren ------------
  if (file.exists(uv_datei)) {
    uv_roh <- readRDS(uv_datei)
  } else {
    data(world.cities, package = "maps", envir = environment())
    hauptstaedte <- world.cities %>%
      filter(capital == 1) %>%
      mutate(iso3c = countrycode(country.etc, origin = "country.name", destination = "iso3c", warn = FALSE)) %>%
      filter(iso3c %in% iso3_list) %>%
      group_by(iso3c) %>%
      slice_max(order_by = pop, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      select(iso3c, lat, lon = long)
    
    uv_roh <- pmap_dfr(hauptstaedte, function(iso3c, lat, lon) {
      message(format(Sys.time(), "%H:%M:%S"), "  UV laden: ", iso3c)
      Sys.sleep(0.5)
      tryCatch(
        get_power(community = "ag", lonlat = c(lon, lat), pars = "ALLSKY_SFC_UV_INDEX",
                  dates = c("2020-01-01", "2023-05-05"), temporal_api = "daily") %>%
          transmute(iso3c = iso3c, date = as.Date(YYYYMMDD), uv_index = ALLSKY_SFC_UV_INDEX),
        error = function(e) { message("  Fehler bei ", iso3c, ": ", conditionMessage(e)); NULL }
      )
    })
    dir.create(dirname(uv_datei), recursive = TRUE, showWarnings = FALSE)
    saveRDS(uv_roh, uv_datei)
  }
  
  uv <- uv_roh %>%
    group_by(iso3c) %>%
    arrange(date, .by_group = TRUE) %>%
    mutate(
      uv_s = as.numeric(stats::filter(uv_index, rep(1 / 31, 31), sides = 2)),
      uv_c = uv_s - mean(uv_s, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    select(iso3c, date, uv_c)
  
  # 3. Stringency ---------------------------------------------------------------
  stringency <- read_csv(oxcgrt_datei, show_col_types = FALSE) %>%
    filter(Jurisdiction == "NAT_TOTAL", CountryCode %in% iso3_list) %>%
    transmute(iso3c = CountryCode, date = ymd(as.character(Date)),
              stringency_index = StringencyIndex_Average)
  
  # 4. Saisonbereinigung ab start_datum -------------------------------------------
  dat <- mob %>%
    inner_join(uv, by = c("iso3c", "date")) %>%
    left_join(stringency, by = c("iso3c", "date")) %>%
    filter(date >= start_datum)
  
  fit_saison <- lm(mobil_7d ~ stringency_index + uv_c + factor(iso3c), data = dat)
  c_uv <- coef(fit_saison)[["uv_c"]]
  message("Saisoneffekt c = ", round(c_uv, 3))
  
  dat <- dat %>%
    mutate(mobil_norm = mobil_7d - c_uv * uv_c) %>%
    filter(!is.na(mobil_norm), !is.na(uv_c))
  
  # 5. Zerlegung pro Land: mobil_norm = Trend + s * uv_c + Rest -----------------
  zerlegung <- dat %>%
    arrange(iso3c, date) %>%
    group_by(iso3c) %>%
    mutate(t = as.numeric(date - min(date)) / 365) %>%
    group_modify(~ {
      f <- lm(mobil_norm ~ t + uv_c, data = .x)
      tibble(date = .x$date, rest = resid(f), saison_anpassung = coef(f)[["uv_c"]])
    }) %>%
    ungroup()
  
  # Rest mit zentriertem 31-Tage-Mittel glätten (je 15 Tage davor und danach)
  zerlegung <- zerlegung %>%
    group_by(iso3c) %>%
    mutate(rest_31 = as.numeric(stats::filter(rest, rep(1 / 31, 31), sides = 2))) %>%
    ungroup()
  
  if (rueckgabe == "rest") return(select(zerlegung, iso3c, date, rest, rest_31))
  
  zerlegung %>%
    group_by(iso3c) %>%
    summarise(saison_anpassung = first(saison_anpassung),       # > 0: im Winter stärker reduziert
              stop_and_go_mad  = mad(rest_31, na.rm = TRUE),     # robuste Variabilität des geglätteten Rests
              .groups = "drop")
}

# ------------------------------------------------------------------------------
# 6. Kennzahlen berechnen und an df_complete_all anhängen
# ------------------------------------------------------------------------------
mobilitaet <- berechne_mobilitaetskennzahlen(iso3_list = unique(df_complete_all$iso3c))

df_complete_all <- df_complete_all %>%
  select(-any_of(c("saison_anpassung", "stop_and_go", "stop_and_go_mad"))) %>%   # falls schon vorhanden
  left_join(mobilitaet, by = "iso3c")

cat("Länder mit Mobilitätskennzahlen:", sum(!is.na(df_complete_all$stop_and_go_mad)),
    "von", nrow(df_complete_all), "\n")

# ------------------------------------------------------------------------------
# 7. Erweitertes Vulnerabilitätsmodell
# ------------------------------------------------------------------------------
model_5 <- df_complete_all %>%
  {lm(scale(excess_mort) ~ scale(age_65plus) + scale(vacc) + (scale(age_65plus)*scale(vacc)) +
        scale(stop_and_go_mad), .)}
summary(model_5)

# ------------------------------------------------------------------------------
# 8. Rest über die Zeit für ausgewählte Länder (31-Tage-Mittel) 
#als visuelle prüfung der größeren variabilität bei ländern mit geringerer übersterblichkeit bzw. der geringeren Variabilität
# bei ländern mit höherer übersterblichkeit als durch Modell 4 erwartet
# ------------------------------------------------------------------------------
laender_A <- c("RUS", "ARG", "BRA", "CHL", "MEX")
laender_B <- c("NOR", "ROU", "CHE", "MNG", "AUS")

rest_auswahl <- berechne_mobilitaetskennzahlen(
  iso3_list = unique(df_complete_all$iso3c),
  rueckgabe = "rest"
) %>%
  filter(iso3c %in% c(laender_A, laender_B)) %>%
  mutate(
    kategorie = if_else(iso3c %in% laender_A, "A", "B"),
    land      = factor(countrycode(iso3c, "iso3c", "country.name.de"),
                       levels = countrycode(c(laender_A, laender_B), "iso3c", "country.name.de"))
  )

ggplot(rest_auswahl, aes(x = date, y = rest_31, color = kategorie)) +
  geom_hline(yintercept = 0, color = "grey60") +
  geom_line(linewidth = 0.4) +
  facet_wrap(~ land, ncol = 5) +
  labs(title = "Rest der Mobilität nach Trend und Saison (31-Tage-Mittel)",
       x = "Datum", y = "Rest (Prozentpunkte)", color = "Kategorie") +
  theme_minimal(base_size = 9) +
  theme(legend.position = "bottom")

###################################################################################
#test auf signifikanten zugewinn durch berücksichtigung des gegensteuerns im modell
###################################################################################

m6_67 <- lm(scale(excess_mort) ~ scale(age_65plus) * scale(vacc) +
              scale(stop_and_go_mad), data = dat67)
summary(m6_67)

tibble(
  modell        = c("Modell 4", "+ Gegensteuern", "+ Gegensteuern + saisonale Anpassung"),
  r2_adjustiert = c(summary(m4_67)$adj.r.squared, summary(m6_67)$adj.r.squared,
                    summary(m5_67)$adj.r.squared),
  aic           = c(AIC(m4_67), AIC(m6_67), AIC(m5_67))
)

anova(m4_67, m6_67)



# ==============================================================================
# Fazit
#
# Zusammenfassend steht von allen geprüften Kennzahlen des Gegensteuerns nur
# dessen Stärke in einem robusten Zusammenhang mit der Übersterblichkeit: Länder,
# deren Mobilität stärker über Trend und Saison hinaus schwankte, hatten bei
# gleicher Altersstruktur und Impfquote eine geringere Übersterblichkeit. Dieser
# Zusammenhang blieb über verschiedene Startzeitpunkte, Streuungsmaße, Glättungen,
# alle sechs Mobilitätskategorien und den Ausschluss einzelner Länder bestehen.
# Er ist zudem vergleichsweise belastbar, weil eine umgekehrte Kausalität, bei der
# schwere Wellen ein stärkeres Gegensteuern auslösen, einen positiven und keinen
# negativen Zusammenhang erzeugen würde.
#
# Für die zeitliche Struktur des Gegensteuerns, also seine saisonale Ausrichtung,
# die Rücknahme von Reduktionen und deren Beständigkeit, fanden sich dagegen keine
# Zusammenhänge in der von Neuwirth et al. (2020) und Neuwirth & Gruber (2022)
# erwarteten Richtung. Diese Kennzahlen werden in Beobachtungsdaten auf
# Länderebene vermutlich überwiegend von der Reaktion auf das Infektionsgeschehen
# geprägt: Schwere und lange Wellen führen zu ausgeprägtem, saisonal gebündeltem
# und anhaltendem Gegensteuern und gehen zugleich mit hoher Übersterblichkeit
# einher. Wirkung und Reaktion lassen sich mit diesem Design deshalb nicht trennen.
#
# Die in den Modellstudien beschriebenen Mechanismen werden durch die vorliegenden
# Ergebnisse folglich weder bestätigt noch widerlegt. Ihre Prüfung erfordert
# Ansätze, die die zeitliche Abfolge von Infektionen, Kontaktverhalten und
# Sterblichkeit innerhalb der Länder abbilden, etwa kalibrierte Simulationsmodelle
# oder Analysen mit Daten zur tatsächlichen Infektionsdynamik (z.B. Zeitreihe der Virulenz im Abwasser).

#gesamtes Protokoll Claude: https://claude.ai/chat/ee9427b2-c5c3-47ac-8c06-69109c7dc849?artifact=052346fa-ef79-41c1-a176-a0f168a998b4

# ==============================================================================