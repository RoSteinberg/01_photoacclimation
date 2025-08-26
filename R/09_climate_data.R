# Pakete laden
library(tidyverse)
library(lubridate)
library(flextable)
library(officer)

# Daten einlesen
sylt <- read_csv("data/climate_sylt_19370101_20241231.csv")

# Datum umwandeln
sylt <- sylt %>%
  mutate(DATE = ymd(MESS_DATUM),
         Month = month(DATE, label = TRUE, abbr = FALSE),
         Year = year(DATE)) %>%
  filter(Year == 2022, Month %in% c("July", "September"))

# Berechnung der Mittelwerte und Standardabweichungen nach Monat
summary_sylt <- sylt %>%
  group_by(Month) %>%
  summarise(
    SDK_Mean = mean(SDK, na.rm = TRUE),
    SDK_SD   = sd(SDK, na.rm = TRUE),
    TMK_Mean = mean(TMK, na.rm = TRUE),
    TMK_SD   = sd(TMK, na.rm = TRUE),
    TXK_Mean = mean(TXK, na.rm = TRUE),
    TXK_SD   = sd(TXK, na.rm = TRUE),
    TNK_Mean = mean(TNK, na.rm = TRUE),
    TNK_SD   = sd(TNK, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = -Month,
               names_to = c("Variable", "Stat"),
               names_sep = "_") %>%
  pivot_wider(names_from = Stat, values_from = value) %>%
  relocate(Month, Variable)

# Erstelle eine schöne Tabelle
ft <- flextable(summary_sylt) %>%
  set_header_labels(
    Month = "Month",
    Variable = "Variable",
    Mean = "Mean",
    SD = "SD"
  ) %>%
  autofit()

# Word-Dokument erzeugen
doc <- read_docx() %>%
  body_add_par("Klimadaten Sylt – Juli und September 2022", style = "heading 1") %>%
  body_add_flextable(ft)

# Dokument speichern
print(doc, target = "output/klimadaten_sylt_summary.docx")

################################################

# t-Tests durchführen
test_results <- sylt %>%
  select(Month, SDK, TMK, TXK, TNK) %>%
  pivot_longer(cols = -Month, names_to = "Variable", values_to = "Wert") %>%
  group_by(Variable) %>%
  summarise(
    t_test = list(t.test(Wert ~ Month)),
    .groups = "drop"
  ) %>%
  mutate(
    p_value = map_dbl(t_test, ~ .x$p.value),
    mean_diff = map_dbl(t_test, ~ diff(rev(.x$estimate))),
    signif = case_when(
      p_value < 0.001 ~ "***",
      p_value < 0.01 ~ "**",
      p_value < 0.05 ~ "*",
      TRUE ~ "n.s."
    )
  ) %>%
  select(Variable, mean_diff, p_value, signif)

# p-Werte formatieren
test_results <- test_results %>%
  mutate(
    p_value = formatC(p_value, format = "e", digits = 2),
    mean_diff = round(mean_diff, 2)
  )

# Tabelle als Flextable
ft_test <- flextable(test_results) %>%
  set_header_labels(
    Variable = "Variable",
    mean_diff = "Differenz (July - Sept.)",
    p_value = "p-Wert",
    signif = "Signifikanz"
  ) %>%
  autofit()

# Word-Dokument ergänzen
doc <- doc %>%
  body_add_par("Signifikanztests (t-Test): July vs. September 2022", style = "heading 1") %>%
  body_add_flextable(ft_test)

# Speichern
print(doc, target = "output/reports/climate_sylt_summary.docx")

