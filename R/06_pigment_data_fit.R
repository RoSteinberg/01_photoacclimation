pigment <- pigment %>%
  filter(month %in% c("July", "September"),
         pigment %in% c("Chlorophyll a", "Diadinoxanthin", "Diatoxanthin")) %>%
  mutate(
    site = as.factor(site),
    pigment = as.factor(pigment),
    month = as.factor(month)
  ) %>%
  group_by(site, pigment, month)

# Summarise
summary_data <- pigment %>%
  summarise(
    mean_conc = mean(Conc, na.rm = TRUE),
    sd_conc = sd(Conc, na.rm = TRUE),
    .groups = "drop"
  )

# Reshape to wide format for ratio computation
pigment_wide <- summary_data %>%
  select(-sd_conc) |>
  pivot_wider(names_from = pigment, values_from = mean_conc) %>%
  mutate(
    ratio_chl_ddx = Diadinoxanthin / `Chlorophyll a`,
    ratio_chl_dtx = Diatoxanthin / `Chlorophyll a`,
    ratio_chl_sum = (Diadinoxanthin + Diatoxanthin) / `Chlorophyll a`
  )

