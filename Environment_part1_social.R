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

# 1. Liste mit 79 ISO3-Ländercodes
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

# 2. Hauptstädte und Koordinaten ermitteln
data(world.cities)

capitals_df <- world.cities %>%
  filter(capital == 1) %>%
  mutate(iso3c = countrycode(country.etc, origin = "country.name", destination = "iso3c")) %>%
  filter(iso3c %in% iso3_list) %>%
  group_by(iso3c) %>%
  slice_max(order_by = pop, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(iso3c, capital_name = name, lat, lon = long)

# 3. Funktion zum Abrufen der NASA POWER UV-Daten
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

# 4. Lokale OxCGRT-Datei aus data_raw/stringency einlesen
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

# 5. UV-Daten und Stringency Index zusammenführen
stringency_uv_data <- uv_panel_data %>%
  left_join(oxcgrt_df, by = c("iso3c", "date"))

############################################
#Calculate Social Distancing Excess/Deficit
############################################

# 1. Zeitraum filtern und globale Standardabweichungen berechnen
df_period <- stringency_uv_data %>%
  filter(date > as.Date("2020-04-01"), date < as.Date("2023-05-05")) %>%
  arrange(iso3c, date)

sd_str <- sd(df_period$stringency_index, na.rm = TRUE)
sd_uv  <- sd(df_period$uv_index, na.rm = TRUE)

# 2. Länder mit komplett fehlenden Daten (z.B. ARM) erkennen und ausschließen
valid_countries <- df_period %>%
  group_by(iso3c) %>%
  summarise(
    n_valid_str = sum(!is.na(stringency_index)),
    n_valid_uv  = sum(!is.na(uv_index))
  ) %>%
  filter(n_valid_str > 10 & n_valid_uv > 10)

excluded <- setdiff(unique(df_period$iso3c), valid_countries$iso3c)
if (length(excluded) > 0) {
  message("Folgende Länder wurden wegen fehlender Daten ausgeschlossen: ", paste(excluded, collapse = ", "))
}

# 3. Risiko-Index berechnen, einzelne Lücken interpolieren, ins Positive verschieben & auf Integral = 1 normalisieren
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
    # Auf Integral (Summe über alle Tage) = 1 normalisieren
    r_t = valve_pos / sum(valve_pos)
  ) %>%
  ungroup()

# 4. Differenzengleichung für Tank 1 und Tank 2
simulate_tanks_discrete <- function(r_t, c_out) {
  n <- length(r_t)
  tank1 <- numeric(n)
  tank2 <- numeric(n)
  
  S <- 1.0 # Tank 1 initialisiert mit 1
  H <- 0.0 # Tank 2 anfangs leer
  
  for (t in seq_len(n)) {
    # Auslass 1: r_t * aktueller Inhalt von Tank 1
    out1 <- r_t[t] * S
    S <- S - out1
    
    # Zufluss in Tank 2 minus konstanter Abfluss Auslass 2 (wenn Tank 2 leer -> Abfluss = 0)
    H_after_inflow <- H + out1
    out2 <- if (H_after_inflow > 0) min(H_after_inflow, c_out) else 0
    H <- H_after_inflow - out2
    
    tank1[t] <- S
    tank2[t] <- H
  }
  
  tibble(tank1 = tank1, tank2_level = tank2)
}

# Konstanter Abfluss Auslass 2: mittlerer Index (1/N) * halbes Integral (0.5)
n_days <- n_distinct(tank_input$date)
c_out_const <- (1 / n_days) * 0.5

# 5. Simulation für alle gültigen Länder durchführen
sim_results <- tank_input %>%
  group_by(iso3c) %>%
  group_modify(~ bind_cols(.x, simulate_tanks_discrete(.x$r_t, c_out = c_out_const))) %>%
  ungroup()

# 6. Kapazität C2 kalibrieren (Maximum des effizientesten Landes * 0.99)
C2_calibrated <- sim_results %>%
  group_by(iso3c) %>%
  summarise(peak_tank2 = max(tank2_level[is.finite(tank2_level)])) %>%
  summarise(min_peak = min(peak_tank2)) %>%
  pull(min_peak) * 0.99

message("Kalibrierte Kapazität C2: ", round(C2_calibrated, 4))

# 7. Überlauf (Ineffizienz) berechnen & Ranking ausgeben
tank_ranking <- sim_results %>%
  group_by(iso3c) %>%
  summarise(
    peak_tank2      = max(tank2_level),
    overflow_ineff  = sum(pmax(0, tank2_level - C2_calibrated)),
    remaining_tank1 = last(tank1)
  ) %>%
  arrange(desc(overflow_ineff))

tank_ranking %>%
  dplyr::arrange(-overflow_ineff) %>%
  print(., n = 80)

print(tank_ranking, n = 80)

dplyr::left_join(
  df_complete_all,
  tank_ranking,
  by = c("iso3c" = "iso3c")
) %>%
  {lm(.$excess_mort ~ .$overflow_ineff)} %>%   
  summary()