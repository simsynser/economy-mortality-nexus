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

# 1. Globale Standardabweichungen für den Zeitraum berechnen
sd_stringency <- stringency_uv_data %>%
  filter(date > as.Date("2020-04-01"), date < as.Date("2021-04-01")) %>%
  pull(stringency_index) %>%
  sd(na.rm = TRUE)

sd_uv <- stringency_uv_data %>%
  filter(date > as.Date("2020-04-01"), date < as.Date("2021-04-01")) %>%
  pull(uv_index) %>%
  sd(na.rm = TRUE)

# 2. Facet-Plot über alle 79 Länder mit einheitlicher y-Achse
stringency_uv_data %>%
  filter(date > as.Date("2020-04-01"), date < as.Date("2021-04-01")) %>%
  group_by(iso3c) %>%
  mutate(
    norm_str = (stringency_index - mean(stringency_index, na.rm = TRUE)) / sd_stringency +
      (uv_index - mean(uv_index, na.rm = TRUE)) / sd_uv
  ) %>%
  ungroup() %>%
  ggplot(aes(x = date, y = norm_str)) +
  geom_hline(yintercept = 0, color = "red", linewidth = 0.3, linetype = "dashed") +
  geom_line(linewidth = 0.4) +
  facet_wrap(~ iso3c, ncol = 8, scales = "fixed") + # scales = "fixed" erzwingt gleiche y-Achse
  labs(
    title = "UV-normalisierte Stringenz (Alle 79 Länder)",
    x = NULL,
    y = "z_str + z_uv"
  ) +
  theme_minimal(base_size = 8) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  )






