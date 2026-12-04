# mobility_retail_kategorien_saisonbereinigt.R
# Google Mobility "Retail and Recreation", saisonbereinigt über UV (bei gleicher Stringency),
# dann: aktueller Wert minus Mittel aller vorangegangenen Tage.
# 12 Länder als einzelne Linien, eingefärbt nach Kategorie A und B.

#Anmerkung: Eigentlich sollte die saisonbereinigte Funktion eine Nulllinie sein, wenn die Kontaktreduktion der Saison folgt
#Bei der bisherigen Realosierung scheint es, dass jene die tatsächlich eine Höhere Übersterblichkeit haben als mit der OLS (healthcare*age) erwartet
#zu beginn zu viel und dann zu wenig kontaktreduktion hatten
#letztendlich geht es aber immer darum, dass die schweren fälle unter den Kapazitätsgrenzen des gesundheitssystems bleiben
#zu viel kontaktreduktion im sommer kann die wintrwelle verstärken und daher insgesamt mehr todesfälle verursachen als bei weniger kontaktreduktion im sommer
#zusätzlich sollte dieser effekt mit dem gesundheitssystemskapazitäten in wechselwirkung stehen age*healthcare*socialdistancing (hohes alter, schlechtes gesundheitssystem, mit unausgeglichenem social distancing bewirkt max. übersterblichkeit)
#mit gwr nicht-stationarität der effekte testen!
#https://claude.ai/chat/ee9427b2-c5c3-47ac-8c06-69109c7dc849?artifact=052346fa-ef79-41c1-a176-a0f168a998b4

library(tidyverse)
library(lubridate)
library(countrycode)
library(maps)
library(nasapower)

#countries underestimated excess mortality in healthcare*age OLS
kat_A <- c("USA", "GBR", "TUR", "ZAF", "SVK", "SRB", "KNA", "RUS", "PRT", "PHL",
           "PRY", "MEX", "MKD", "LTU", "LVA", "KAZ", "JPN", "ITA", "GRC", "GEO",
           "EGY", "ECU", "CRI", "CHL", "BGR", "BRN", "BRA", "BEL", "AZE", "ARM",
           "ARG", "ALB")

#countries overestimated excess mortality in healthcare*age OLS
kat_B <- c("TUN", "THA", "CHE", "SWE", "ESP", "KOR", "SVN", "SGP", "SYC", "ROU",
           "QAT", "POL", "OMN", "NOR", "NZL", "NLD", "MNE", "MNG", "MDA", "MUS",
           "MLT", "MYS", "LUX", "KGZ", "KWT", "JOR", "ISR", "IRL", "ISL", "HUN",
           "DEU", "FRA", "FIN", "EST", "DOM", "DNK", "CZE", "CYP", "HRV", "CAN",
           "BIH", "BRB", "AUT", "AUS", "DZA")

# Alle 79 Länder für die Schätzung des Saisoneffekts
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

# ------------------------------------------------------------------------------
# 1. Mobility
# ------------------------------------------------------------------------------
mob_df <- read_csv(
  file.path("data_raw", "mobility", "Global_Mobility_Report (1).csv"),
  col_types  = cols(.default = col_character()),
  col_select = c(country_region_code, sub_region_1, sub_region_2, metro_area, date,
                 retail_and_recreation_percent_change_from_baseline),
  na = c("")
) %>%
  filter(is.na(sub_region_1), is.na(sub_region_2), is.na(metro_area)) %>%
  mutate(
    iso3c  = countrycode(country_region_code, origin = "iso2c", destination = "iso3c", warn = FALSE),
    date   = as.Date(date),
    retail = as.numeric(retail_and_recreation_percent_change_from_baseline)
  ) %>%
  filter(iso3c %in% iso3_list) %>%
  select(iso3c, date, retail) %>%
  arrange(iso3c, date) %>%
  group_by(iso3c) %>%
  mutate(retail_7d = as.numeric(stats::filter(retail, rep(1 / 7, 7), sides = 2))) %>%
  ungroup()

# ------------------------------------------------------------------------------
# 2. UV (NASA POWER, Hauptstadt), nur laden falls nicht schon im Arbeitsspeicher
# ------------------------------------------------------------------------------
if (!exists("uv_panel_data") || nrow(uv_panel_data) == 0) {
  data(world.cities)
  capitals_df <- world.cities %>%
    filter(capital == 1) %>%
    mutate(iso3c = countrycode(country.etc, origin = "country.name", destination = "iso3c")) %>%
    filter(iso3c %in% iso3_list) %>%
    group_by(iso3c) %>%
    slice_max(order_by = pop, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(iso3c, lat, lon = long)
  
  uv_panel_data <- pmap_dfr(capitals_df, function(iso3c, lat, lon) {
    Sys.sleep(0.5)
    tryCatch(
      get_power(community = "ag", lonlat = c(lon, lat), pars = "ALLSKY_SFC_UV_INDEX",
                dates = c("2020-01-01", "2023-05-05"), temporal_api = "daily") %>%
        transmute(iso3c = iso3c, date = as.Date(YYYYMMDD), uv_index = ALLSKY_SFC_UV_INDEX),
      error = function(e) NULL
    )
  })
}

# ------------------------------------------------------------------------------
# 3. Stringency (OxCGRT)
# ------------------------------------------------------------------------------
oxcgrt_df <- read_csv(file.path("data_raw", "stringency", "OxCGRT_compact_national_v1.csv"),
                      show_col_types = FALSE) %>%
  filter(Jurisdiction == "NAT_TOTAL", CountryCode %in% iso3_list) %>%
  transmute(iso3c = CountryCode, date = ymd(as.character(Date)), stringency_index = StringencyIndex_Average)

# ------------------------------------------------------------------------------
# 4. Saisoneffekt schätzen und abziehen
#    retail_7d = Länderniveau + b * Stringency + c * UV_zentriert
# ------------------------------------------------------------------------------
d <- mob_df %>%
  inner_join(uv_panel_data %>% select(iso3c, date, uv_index), by = c("iso3c", "date")) %>%
  left_join(oxcgrt_df, by = c("iso3c", "date")) %>%
  group_by(iso3c) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    uv_s = as.numeric(stats::filter(uv_index, rep(1 / 31, 31), sides = 2)),
    uv_c = uv_s - mean(uv_s, na.rm = TRUE)
  ) %>%
  ungroup()

fit  <- lm(retail_7d ~ stringency_index + uv_c + factor(iso3c), data = d)
c_uv <- coef(fit)[["uv_c"]]
print(summary(fit)$coefficients[c("stringency_index", "uv_c"), ])

d <- d %>% mutate(retail_norm = retail_7d - c_uv * uv_c)

# ------------------------------------------------------------------------------
# 5. Differenz zum Mittel aller vorangegangenen Tage, 12 Länder
# ------------------------------------------------------------------------------
plot_df <- d %>%
  filter(iso3c %in% c(kat_A, kat_B)) %>%
  mutate(kategorie = if_else(iso3c %in% kat_A, "A", "B")) %>%
  group_by(iso3c) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    mean_prev = lag(cumsum(replace_na(retail_norm, 0)) / cumsum(!is.na(retail_norm))),
    diff_prev = retail_norm - mean_prev
  ) %>%
  ungroup()

ggplot(plot_df, aes(x = date, y = diff_prev, group = iso3c, color = kategorie)) +
  geom_line(linewidth = 0.2) +
  labs(x = "Datum",
       y = "Retail and Recreation (saisonbereinigt): aktueller Wert minus Mittel aller vorangegangenen Tage (Prozentpunkte)",
       color = "Kategorie") +
  theme_minimal(base_size = 9)

# ------------------------------------------------------------------------------
# 6. Median je Kategorie
# ------------------------------------------------------------------------------
median_df <- plot_df %>%
  group_by(kategorie, date) %>%
  summarise(diff_prev = median(diff_prev, na.rm = TRUE), .groups = "drop")

ggplot(median_df, aes(x = date, y = diff_prev, color = kategorie)) +
  geom_line(linewidth = 0.5) +
  labs(x = "Datum",
       y = "Retail and Recreation (saisonbereinigt): Median der Kategorie (Prozentpunkte)",
       color = "Kategorie") +
  theme_minimal(base_size = 9)