# Environment_part1_social.R — Get UV and stringency data & derive social distancing efficiency indicator
# -------------------------------------------------------------------------
#
# Hypothesis is based on articles 2020_InvestigatingDuration.pdf and 2022_TurningPoints.pdf:
#
# 1. all sky uv index (radiation and cloud) represents flu and covid seasonality
# 2. relative excess of social distancing during covid-off-season lowers the social distancing efficiency indicator because
#    commitment in upcoming peak-season is lower and transmission is higher which together increases the probability of overwhelmed healthcare and surplus fatalities
# 3. relative excess of social distancing in peak seasons early in the pandemic as compared to peak-seasons later in the pandemic lowers the social distancing efficiency indicator because
#    stringent social distancing early on only delays large outbreaks to later peak seasons which results in overwhelmed healthcare and surplus fatalities
# 
# relative excess/deficit social distancing is calculated as discrepancy between z-standardized uv (seasonal pressure) and z-standardized social distancing stringency (responds)
# problem: am äquator ist die standardabweichung bei uv sehr gering, wodurch der score bei geringstem anstieg künstlich aufgeblasen wird (frage an ki)
# erstellt mit: https://www.google.com/search?q=wann+ist+in+argentinien+die+k%C3%BChle+schnupfen+und+grippezeit&sca_esv=8d723bd61f16b6de&sxsrf=AKL5yDimaWs6B5Ghym9_Pih81QxsNiBYzQ%3A1795768505110&source=hp&ei=uUAJa-6xBNPSi-gP_4G1sQg&iflsig=AHSINFcAAAAAawlOybrlpPeykK8upfYO51ZH9ucCpWZC&ved=2ahUKEwiu8t_-3qeYAxVT6QIHHf9ALYYQ4dUDegQIABAp&uact=5&oq=wann+ist+in+argentinien+die+k%C3%BChle+schnupfen+und+grippezeit&gs_lp=Egdnd3Mtd2l6Ijt3YW5uIGlzdCBpbiBhcmdlbnRpbmllbiBkaWUga8O8aGxlIHNjaG51cGZlbiB1bmQgZ3JpcHBlemVpdDIFEAAY7wUyCBAAGIAEGKIEMggQABiABBiiBDIFEAAY7wUyCBAAGIAEGKIESOlcUABYyVtwAHgAkAEAmAGjAaABoC2qAQUyOS4yObgBA8gBAPgBAZgCOqACii_CAgsQABiABBixAxiDAcICERAuGIAEGLEDGIMBGMcBGNEDwgIOEAAYgAQYigUYsQMYgwHCAhEQABiABBiKBRiNBhixAxiDAcICBRAAGIAEwgIOEC4YgAQYsQMYxwEYrwHCAggQABiABBixA8ICCBAuGIAEGLEDwgIREAAYgAQYigUYsQMYgwEYtAfCAgsQABiABBiSAxi4BMICCxAAGIAEGIoFGJIDwgIIEAAYgAQYyQPCAggQABiABBi0B8ICDhAAGIAEGLEDGIMBGLQHwgIGEAAYFhgewgIIEAAYFhgeGArCAgUQIRifBcICCBAAGIkFGKIEwgIFECEYoAHCAgcQIRgKGKABmAMAkgcFMjguMzCgB5yoArIHBTI4LjMwuAeKL8IHCTQuMzguMTUuMcgHgQGACAE&sclient=gws-wiz&mstk=AUtExfBOeSpN_Ocd-382bN5r-6aQfuNkWW8juER8fNytvNrAjUidgmaFPAbYvBLSDAPb3_75ZxMU42rQLi_0KJu2qpLP5AbvQ7sM8tDlUJifs0RQZMNyW_MRzEHDhqT859Y5WM7_VVMDD2YLELyw9EFgIXkSqywl2UgdQ--vKXwvYrikifClP93CaZK9Gm-MJG55_1movf4m5jga0shTaKcpyEuNZZxHCgWIpV0aJo-7CcoexEz7hVhnoOUwa1weK1FIoYMtq6g&csuir=1&aioh=3&udm=50#aof=1
# -------------------------------------------------------------------------

# ==============================================================================
# 1. LISTE MIT 79 ISO3-LÄNDERCODES
# ==============================================================================
iso3_list <- c(
  "ALB", "DZA", "ARG", "ARM", "AUS", "AUT", "AZE", "BRB", "BEL", "BIH",
  "BRA", "BRN", "BGR", "CAN", "CHL", "CRI", "HRV", "CYP", "CZE", "DNK",
  "DOM", "ECU", "EGY", "EST", "FIN", "FRA", "GEO", "DEU", "GRC", "HUN",
  "ISL", "IRL", "ISR", "ITA", "JPN", "JOR", "KAZ", "KWT", "KGZ", "LVA",
  "LTU", "LUX", "MYS", "MLT", "MUS", "MEX", "MDA", "MNG", "MNE", "NLD",
  "NZL", "MKD", "NOR", "OMN", "PRY", "PHL", "POL", "PRT", "QAT", "ROU",
  "RUS", "KNA", "SRB", "SYC", "SGP", "SVK", "SVN", "ZAF", "KOR", "ESP",
  "SWE", "CHE", "THA", "TUN", "TUR", "GBR", "USA", "URY", "UZB"
)

# ==============================================================================
# 2. HAUPTSTÄDTE UND KOORDINATEN ERMITTELN
# ==============================================================================
data(world.cities)

capitals_df <- world.cities %>%
  filter(capital == 1) %>%
  mutate(iso3c = countrycode(country.etc, origin = "country.name", destination = "iso3c")) %>%
  filter(iso3c %in% iso3_list) %>%
  group_by(iso3c) %>%
  slice_max(order_by = pop, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(iso3c, capital_name = name, lat, lon = long)

# ==============================================================================
# 3. FUNKTION ZUM ABRUFEN DER NASA POWER UV-DATEN
# ==============================================================================
fetch_uv_data <- function(iso3c, capital_name, lat, lon) {
  message("Lade UV-Daten für: ", iso3c, " (", capital_name, ")...")
  Sys.sleep(0.5)
  
  tryCatch({
    df <- get_power(
      community = "ag",
      lonlat = c(lon, lat),
      pars = "ALLSKY_SFC_UV_INDEX",
      dates = c("2020-01-01", "2023-05-05"),
      temporal_api = "daily"
    )
    
    df %>%
      mutate(
        iso3c = iso3c,
        capital = capital_name,
        date = as.Date(YYYYMMDD)
      ) %>%
      select(iso3c, capital, date, lat = LAT, lon = LON, uv_index = ALLSKY_SFC_UV_INDEX)
    
  }, error = function(e) {
    warning("Fehler bei ", iso3c, " (", capital_name, "): ", e$message)
    return(NULL)
  })
}

# UV-Daten nur herunterladen, falls sie noch nicht im Environment existieren
if (!exists("uv_panel_data") || nrow(uv_panel_data) == 0) {
  uv_panel_data <- pmap_dfr(capitals_df, fetch_uv_data)
} else {
  message("uv_panel_data bereits im Arbeitsspeicher vorhanden – überspringe NASA-Download.")
}

# ==============================================================================
# 4. LOKALE OxCGRT-DATEI EINLESEN & MIT UV ZUSAMMENFÜHREN
# ==============================================================================
dest_file <- file.path("data_raw", "stringency", "OxCGRT_compact_national_v1.csv")

if (!file.exists(dest_file)) {
  stop("Datei nicht gefunden unter: ", file.path(getwd(), dest_file))
}

message("Lese OxCGRT CSV-Datei ein...")
oxcgrt_raw <- read_csv(dest_file, show_col_types = FALSE)

oxcgrt_df <- oxcgrt_raw %>%
  select(
    iso3c = CountryCode,
    Date,
    Jurisdiction,
    stringency_index = StringencyIndex_Average
  ) %>%
  filter(
    Jurisdiction == "NAT_TOTAL",
    iso3c %in% iso3_list
  ) %>%
  mutate(
    date = ymd(as.character(Date))
  ) %>%
  filter(
    date >= as.Date("2020-01-01") & date <= as.Date("2023-05-05")
  ) %>%
  select(iso3c, date, stringency_index)

stringency_uv_data <- uv_panel_data %>%
  left_join(oxcgrt_df, by = c("iso3c", "date"))

# ==============================================================================
# 5. RISIKO-INDEX AUS UV & STRINGENCY BERECHNEN
# ==============================================================================
df_period <- stringency_uv_data %>%
  filter(date > as.Date("2020-04-01"), date < as.Date("2023-05-05")) %>%
  arrange(iso3c, date)

sd_str <- sd(df_period$stringency_index, na.rm = TRUE)
sd_uv  <- sd(df_period$uv_index, na.rm = TRUE)

valid_countries <- df_period %>%
  group_by(iso3c) %>%
  summarise(
    n_valid_str = sum(!is.na(stringency_index)),
    n_valid_uv  = sum(!is.na(uv_index)),
    .groups = "drop"
  ) %>%
  filter(n_valid_str > 10 & n_valid_uv > 10)

excluded <- setdiff(unique(df_period$iso3c), valid_countries$iso3c)
if (length(excluded) > 0) {
  message("Folgende Länder wurden wegen fehlender Daten ausgeschlossen: ", paste(excluded, collapse = ", "))
}

tank_input <- df_period %>%
  filter(iso3c %in% valid_countries$iso3c) %>%
  group_by(iso3c) %>%
  mutate(
    t_idx = row_number(),
    
    # Risiko-Index: positiv = Deficit (Ventil weiter offen), negativ = Excess (gedrosselt)
    risk_raw = -((stringency_index - mean(stringency_index, na.rm = TRUE)) / sd_str +
                   (uv_index - mean(uv_index, na.rm = TRUE)) / sd_uv),
    
    # Einzelne fehlende Tage linear interpolieren
    risk_clean = approx(t_idx, risk_raw, xout = t_idx, rule = 2)$y
  ) %>%
  ungroup() %>%
  mutate(
    # Linear ins Positive verschieben (alle Werte >= 0)
    valve_pos = risk_clean - min(risk_clean, na.rm = TRUE)
  ) %>%
  group_by(iso3c) %>%
  mutate(
    # Auf Integral = 1 pro Jahr normieren (wird in Schritt 6 mit gamma_years skaliert)
    r_t = valve_pos / sum(valve_pos)
  ) %>%
  ungroup()

# ==============================================================================
# 6. ZWEI-TANK-SIMULATION (14-TAGE-LAG & JAHRES-SKALIERUNG GAMMA ≈ 3.088)
# ==============================================================================

# Exakter Skalierungsfaktor: Integral = 1 pro Jahr (365.25 Tage) -> 1128 / 365.25 ≈ 3.0883
n_days <- n_distinct(tank_input$date)
gamma_years <- n_days / 365.25

message("Simulationsdauer: ", n_days, " Tage -> Skalierungsfaktor gamma = ", round(gamma_years, 4))

simulate_tanks_discrete <- function(r_t, lag_days = 14, gamma = gamma_years) {
  n <- length(r_t)
  tank1 <- numeric(n)
  tank2 <- numeric(n)
  out1_vec <- numeric(n)
  out2_vec <- numeric(n)
  
  S <- 1.0 # Tank 1 initialisiert mit 1
  H <- 0.0 # Tank 2 anfangs leer
  
  for (t in seq_len(n)) {
    # Auslass 1: (gamma * r_t) * aktueller Inhalt von Tank 1
    out1 <- min(S, (gamma * r_t[t]) * S)
    S <- S - out1
    out1_vec[t] <- out1
    
    # Auslass 2: entspricht Auslass 1 mit 14 Tagen Verzögerung
    out2 <- if (t > lag_days) out1_vec[t - lag_days] else 0.0
    out2_vec[t] <- out2
    
    # Füllstand Tank 2 aktualisieren
    H <- max(0.0, H + out1 - out2)
    
    tank1[t] <- S
    tank2[t] <- H
  }
  
  tibble(
    tank1       = tank1,
    tank2_level = tank2,
    out1        = out1_vec,
    out2        = out2_vec
  )
}

sim_results <- tank_input %>%
  group_by(iso3c) %>%
  group_modify(~ bind_cols(.x, simulate_tanks_discrete(.x$r_t, lag_days = 14, gamma = gamma_years))) %>%
  ungroup()

# ==============================================================================
# 7. GARANTIERTER ÜBERLAUF & RANKING: ESTIMATED EXCESS MORTALITY
# ==============================================================================

# 7a) CSV mit Regressionsschätzung (estimate) und beobachteter Übersterblichkeit (observed) laden
vuln_file <- "outputs/estimate_residuals_model4.csv"
vuln_df <- read_csv(vuln_file, show_col_types = FALSE) %>%
  select(
    iso3c         = iso_3c,
    observed_em   = observed,
    vuln_estimate = estimate
  )

# 7b) Parameter für den linear-additiven Zusammenhang festlegen
beta <- 0.25
eps  <- 0.05

# 7c) Kalibrierte Basiskapazität C2_base so wählen, dass ALLE Länder überlaufen:
C2_base <- sim_results %>%
  inner_join(vuln_df, by = "iso3c") %>%
  group_by(iso3c, vuln_estimate) %>%
  summarise(peak_tank2 = max(tank2_level[is.finite(tank2_level)]), .groups = "drop") %>%
  mutate(
    cap_factor    = pmax(eps, 1 - beta * vuln_estimate),
    required_base = peak_tank2 / cap_factor
  ) %>%
  summarise(base = min(required_base) * 0.99) %>%
  pull(base)

message("Kalibrierte Basiskapazität C2_base (garantierter Überlauf): ", round(C2_base, 5))

# 7d) Länderspezifische Tank-2-Größe & geschätzte Übersterblichkeit berechnen
em_ranking <- sim_results %>%
  inner_join(vuln_df, by = "iso3c") %>%
  mutate(
    # Negatives estimate (resilient) -> größerer Tank 2
    # Positives estimate (vulnerabel) -> kleinerer Tank 2
    C2_country = C2_base * pmax(eps, 1 - beta * vuln_estimate)
  ) %>%
  group_by(iso3c, observed_em, vuln_estimate, C2_country) %>%
  summarise(
    peak_tank2                 = max(tank2_level),
    estimated_excess_mortality = sum(pmax(0, tank2_level - C2_country)),
    remaining_tank1            = last(tank1),
    .groups = "drop"
  ) %>%
  # 7e) Eindeutige Reihung erstellen (Rang 1 = höchste geschätzte bzw. beobachtete Übersterblichkeit)
  mutate(
    rank_estimated_em = rank(-estimated_excess_mortality, ties.method = "min"),
    rank_observed_em  = rank(-observed_em, ties.method = "min"),
    rank_diff         = rank_estimated_em - rank_observed_em
  ) %>%
  arrange(rank_estimated_em, desc(observed_em))

print(em_ranking, n = 80)

# 7f) Validierung der Reihung via Spearman-Rangkorrelation
cor_spearman <- cor.test(
  em_ranking$estimated_excess_mortality,
  em_ranking$observed_em,
  method = "spearman",
  exact = FALSE
)

cat("\n=== Spearman-Rangkorrelation (Estimated vs. Observed Excess Mortality) ===\n")
print(cor_spearman)






###################
#Durchfluss ventil 1
#####################


# Sicherstellen, dass die Spalte out1 existiert (falls noch eine ältere Version von sim_results geladen ist)
plot_data_out1 <- sim_results %>%
  mutate(out1 = r_t * tank1)

# Referenzwert: durchschnittlicher täglicher Abfluss (gesamtes abgeflossenes Volumen / Anzahl der Tage)
mean_out1_ref <- mean(plot_data_out1$out1, na.rm = TRUE)

# Plot für den Durchfluss durch Ventil 1 (out1 = r_t * S_t) pro Land
plot_out1_all <- ggplot(plot_data_out1, aes(x = date, y = out1)) +
  geom_line(color = "#1f78b4", linewidth = 0.45) +
  # Gestrichelte Referenzlinie für den mittleren täglichen Durchfluss
  geom_hline(
    yintercept = mean_out1_ref,
    linetype = "dashed",
    color = "#e31a1c",
    linewidth = 0.3,
    alpha = 0.7
  ) +
  facet_wrap(~ iso3c, ncol = 8, scales = "fixed") +
  scale_x_date(date_breaks = "1 year", date_labels = "%y") +
  labs(
    title = expression("Täglicher Durchfluss durch Ventil 1 (" * out[1*","*t] == r[t] %.% S[t] * ") pro Land"),
    subtitle = "Effektiver Abfluss aus Tank 1 in Tank 2 (gestrichelte rote Linie = globaler Tagesdurchschnitt)",
    x = "Jahr (2020–2023)",
    y = expression("Durchfluss Ventil 1 (" * out[1*","*t] * ")")
  ) +
  theme_minimal(base_size = 9) +
  theme(
    strip.text = element_text(face = "bold", size = 7.5),
    axis.text.x = element_text(size = 6.5),
    axis.text.y = element_text(size = 6.5),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(0.4, "lines")
  )

# Plot anzeigen
print(plot_out1_all)

######################
#Füllstand Tank 1
#####################

# Plot für den Füllstand von Tank 1 (S_t) über alle Länder mit facet_wrap
plot_tank1_all <- ggplot(sim_results, aes(x = date, y = tank1)) +
  geom_line(color = "#2b5c8f", linewidth = 0.5) +
  # Gestrichelte Referenzlinie bei e^(-1) ≈ 0.368 (theoretischer Endwert bei konstantem r_t)
  geom_hline(
    yintercept = exp(-1),
    linetype = "dashed",
    color = "#e31a1c",
    linewidth = 0.3,
    alpha = 0.7
  ) +
  facet_wrap(~ iso3c, ncol = 8, scales = "fixed") +
  scale_x_date(date_breaks = "1 year", date_labels = "%y") +
  scale_y_continuous(limits = c(0.3, 1.0), breaks = c(0.4, 0.6, 0.8, 1.0)) +
  labs(
    title = expression("Zeitlicher Verlauf des Füllstands in Tank 1 (" * S[t] * ") pro Land"),
    subtitle = "Startwert S_0 = 1.0 (gestrichelte rote Linie = theoretisches Endniveau e^-1 ≈ 0.368)",
    x = "Jahr (2020–2023)",
    y = expression("Füllstand Tank 1 (" * S[t] * ")")
  ) +
  theme_minimal(base_size = 9) +
  theme(
    strip.text = element_text(face = "bold", size = 7.5),
    axis.text.x = element_text(size = 6.5),
    axis.text.y = element_text(size = 6.5),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(0.4, "lines")
  )

# Plot anzeigen
print(plot_tank1_all)


#############################
#Füllstand Tank 2 + Überfluss
#############################

# 1. Länderspezifische Kapazität C2_country an sim_results anfügen
plot_data_tank2 <- sim_results %>%
  inner_join(
    em_ranking %>% select(iso3c, C2_country, rank_estimated_em),
    by = "iso3c"
  )

# 2. Plot für Tank 2 + Überfluss erstellen
plot_tank2_all <- ggplot(plot_data_tank2, aes(x = date)) +
  # Rot schattierte Fläche für den Überfluss (alles oberhalb von C2_country)
  geom_ribbon(
    aes(
      ymin = C2_country,
      ymax = pmax(tank2_level, C2_country)
    ),
    fill = "#e31a1c",
    alpha = 0.45
  ) +
  # Füllstandskurve von Tank 2
  geom_line(
    aes(y = tank2_level),
    color = "#2b5c8f",
    linewidth = 0.5
  ) +
  # Rote horizontale Linie bei der länderspezifischen Überflusshöhe C2_country
  geom_hline(
    aes(yintercept = C2_country),
    color = "#e31a1c",
    linetype = "dashed",
    linewidth = 0.45
  ) +
  facet_wrap(~ iso3c, ncol = 8, scales = "fixed") +
  scale_x_date(date_breaks = "1 year", date_labels = "%y") +
  labs(
    title = expression("Füllstand Tank 2 (" * H[t] * ") & Überfluss (Estimated Excess Mortality) pro Land"),
    subtitle = expression("Rote gestrichelte Linie = länderspezifische Kapazitätsgrenze " * C[2*","*i] * " | Rot gefüllte Fläche = Überfluss"),
    x = "Jahr (2020–2023)",
    y = expression("Füllstand Tank 2 (" * H[t] * ")")
  ) +
  theme_minimal(base_size = 9) +
  theme(
    strip.text = element_text(face = "bold", size = 7.5),
    axis.text.x = element_text(size = 6.5),
    axis.text.y = element_text(size = 6.5),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(0.4, "lines")
  )

# Plot anzeigen
print(plot_tank2_all)

# Als hochauflösendes PNG speichern
ggsave(
  filename = "tank2_ueberfluss_alle_laender.png",
  plot = plot_tank2_all,
  width = 16,
  height = 18,
  dpi = 300
)