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
# 5. KONTAKTRATE PRO TAG & WIDERSTAND AUS UV & STRINGENCY (R0 = 2.0 ANKER)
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

R0_ref   <- 2.0             # Basisreproduktionszahl bei mittlerem UV & Stringency = 0
lag_days <- 14              # Infektiöse Verweildauer in Tank 2 (in Tagen)
H0       <- 0.001           # Kleiner Initialbestand in Tank 2 (0,1 % der Bevölkerung)
c_base   <- R0_ref / lag_days # Basis-Kontaktrate pro Tag (≈ 0.1429/d) bei W = W_ref

tank_input <- df_period %>%
  filter(iso3c %in% valid_countries$iso3c) %>%
  group_by(iso3c) %>%
  mutate(
    t_idx = row_number(),
    
    # Roher Gesamtwiderstand (hohe Stringency + hohes UV = hoher Widerstand)
    resist_raw = (stringency_index / sd_str) + (uv_index / sd_uv),
    
    # Einzelne fehlende Tage linear interpolieren
    resist_clean = approx(t_idx, resist_raw, xout = t_idx, rule = 2)$y,
    
    # Ankerpunkt 1: Widerstand bei mittlerem UV im Land & Stringency = 0 (hier gilt R0 = 2.0)
    W_ref = mean(uv_index, na.rm = TRUE) / sd_uv,
    
    # Ankerpunkt 2: Maximaler Widerstand im Land (hier gilt Rt = 0)
    W_max = max(resist_clean, na.rm = TRUE),
    
    # Linearer Durchlassfaktor (1.0 bei W_ref -> R0=2; 0.0 bei W_max -> Rt=0; >1 im Winter ohne Lockdown)
    resist_factor = pmax(0, (W_max - resist_clean) / (W_max - W_ref)),
    
    # Effektive Kontaktrate pro Tag: c_base * resist_factor
    contact_rate_t = c_base * resist_factor
  ) %>%
  ungroup()

# ==============================================================================
# 6. ZWEI-TANK-SIR-SIMULATION (OUT1 = TANK1 * TANK2 * CONTACT_RATE_T, 14-TAGE-LAG)
# ==============================================================================
n_days      <- n_distinct(tank_input$date)
import_rate <- 1e-6 # Minimaler Hintergrund-Import für Folgewellen

message(
  "Simulationsdauer: ", n_days, " Tage | R0_ref = ", R0_ref,
  " | c_base = ", round(c_base, 4), "/d | H0 = ", H0
)

simulate_tanks_sir <- function(contact_rate_t, lag_days = 14, H0 = 0.001, import_rate = 1e-6) {
  n <- length(contact_rate_t)
  tank1    <- numeric(n)
  tank2    <- numeric(n)
  out1_vec <- numeric(n)
  out2_vec <- numeric(n)
  
  S <- 1.0 - H0 # Tank 1: Susceptibles (99,9 %)
  H <- H0       # Tank 2: Aktive Infizierte (0,1 % Startwert)
  
  for (t in seq_len(n)) {
    # Auslass 1 (Neuinfektionen): Tank1 * Tank2 * Kontaktrate_t (+ Hintergrund-Import)
    out1 <- min(S, S * H * contact_rate_t[t] + import_rate)
    S <- S - out1
    out1_vec[t] <- out1
    
    # Auslass 2 (Genesung/Entlassung): entspricht Auslass 1 mit 14 Tagen Verzögerung
    out2 <- if (t > lag_days) out1_vec[t - lag_days] else (H0 / lag_days)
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
  group_modify(~ bind_cols(.x, simulate_tanks_sir(.x$contact_rate_t, lag_days = lag_days, H0 = H0, import_rate = import_rate))) %>%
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
alpha_vuln <- 0.25
eps        <- 0.05

# 7c) Kalibrierte Basiskapazität C2_base so wählen, dass ALLE Länder überlaufen:
C2_base <- sim_results %>%
  inner_join(vuln_df, by = "iso3c") %>%
  group_by(iso3c, vuln_estimate) %>%
  summarise(peak_tank2 = max(tank2_level[is.finite(tank2_level)]), .groups = "drop") %>%
  mutate(
    cap_factor    = pmax(eps, 1 - alpha_vuln * vuln_estimate),
    required_base = peak_tank2 / cap_factor
  ) %>%
  summarise(base = min(required_base) * 0.99) %>%
  pull(base)

message("Kalibrierte Basiskapazität C2_base (garantierter Überlauf): ", round(C2_base, 5))

# 7d) Länderspezifische Tank-2-Größe, Überlauf & Ranking berechnen
em_ranking <- sim_results %>%
  inner_join(vuln_df, by = "iso3c") %>%
  group_by(iso3c, observed_em, vuln_estimate) %>%
  summarise(
    peak_tank2 = max(tank2_level[is.finite(tank2_level)]),
    cum_inf    = 1 - min(tank1[is.finite(tank1)]),
    .groups    = "drop"
  ) %>%
  mutate(
    C2_country   = C2_base * pmax(eps, 1 - alpha_vuln * vuln_estimate),
    estimated_em = pmax(0, peak_tank2 - C2_country)
  ) %>%
  arrange(desc(estimated_em)) %>%
  mutate(rank_estimated_em = row_number())

print(em_ranking, n = 25)

# 7f) Validierung der Reihung via Spearman-Rangkorrelation
cor_spearman <- cor.test(
  em_ranking$estimated_em,
  em_ranking$observed_em,
  method = "spearman",
  exact = FALSE
)

cat("\n=== Spearman-Rangkorrelation (Estimated vs. Observed Excess Mortality) ===\n")
print(cor_spearman)

# ==============================================================================
# 8. VISUALISIERUNG DES ZWEI-TANK-SIR-SYSTEMS
# ==============================================================================

# 8a) Durchfluss Ventil 1 (Neuinfektionen out1 = S_t * H_t * contact_rate_t)
mean_out1_ref <- mean(sim_results$out1, na.rm = TRUE)

plot_out1_all <- ggplot(sim_results, aes(x = date, y = out1)) +
  geom_line(color = "#1f78b4", linewidth = 0.45) +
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
    title = expression("Täglicher Durchfluss durch Ventil 1 (" * out[1*","*t] == S[t] %.% H[t] %.% c[t] * ") pro Land"),
    subtitle = "Neuinfektionen aus Tank 1 in Tank 2 (gestrichelte rote Linie = globaler Tagesdurchschnitt)",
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

print(plot_out1_all)

# 8b) Füllstand Tank 1 (Susceptibles S_t)
mean_end_tank1 <- sim_results %>%
  group_by(iso3c) %>%
  summarise(end_s = last(tank1), .groups = "drop") %>%
  summarise(m = mean(end_s, na.rm = TRUE)) %>%
  pull(m)

plot_tank1_all <- ggplot(sim_results, aes(x = date, y = tank1)) +
  geom_line(color = "#2b5c8f", linewidth = 0.5) +
  geom_hline(
    yintercept = mean_end_tank1,
    linetype = "dashed",
    color = "#e31a1c",
    linewidth = 0.3,
    alpha = 0.7
  ) +
  facet_wrap(~ iso3c, ncol = 8, scales = "fixed") +
  scale_x_date(date_breaks = "1 year", date_labels = "%y") +
  scale_y_continuous(limits = c(0.0, 1.0), breaks = c(0.0, 0.25, 0.5, 0.75, 1.0)) +
  labs(
    title = expression("Zeitlicher Verlauf des Füllstands in Tank 1 (" * S[t] * ") pro Land"),
    subtitle = paste0("Startwert S0 = 0.999 (gestrichelte rote Linie = mittlerer Endbestand ≈ ", round(mean_end_tank1, 3), ")"),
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

print(plot_tank1_all)

# 8c) Füllstand Tank 2 (H_t) + Überfluss über Kapazitätsgrenze C2_country
plot_data_tank2 <- sim_results %>%
  inner_join(
    em_ranking %>% select(iso3c, C2_country, rank_estimated_em),
    by = "iso3c"
  )

plot_tank2_all <- ggplot(plot_data_tank2, aes(x = date)) +
  geom_ribbon(
    aes(
      ymin = C2_country,
      ymax = pmax(tank2_level, C2_country)
    ),
    fill = "#e31a1c",
    alpha = 0.45
  ) +
  geom_line(
    aes(y = tank2_level),
    color = "#2b5c8f",
    linewidth = 0.5
  ) +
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

print(plot_tank2_all)
