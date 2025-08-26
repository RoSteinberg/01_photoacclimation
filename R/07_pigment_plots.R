library(patchwork)  # for combining plots

# -- JULY: Chlorophyll a only
p1 <- 
  summary_data %>%
  filter(month == "July", pigment == "Chlorophyll a") %>%
  ggplot(aes(x =site, y = mean_conc, fill = site)) +
  geom_col(width = 0.6, color = "black") +
  geom_errorbar(aes(ymin = mean_conc, ymax = mean_conc + sd_conc),
                width = 0.2) +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    title = "July",
    y = "Conc. (µg g⁻¹)", x = NULL,
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20) +
  theme(legend.position = "none",
        axis.text.x = element_blank(), 
        plot.title = element_text(size = 14))

# -- JULY: Xanthophylls
p2 <- summary_data %>%
  filter(month == "July", pigment == "Diadinoxanthin") %>%
  ggplot(aes(x =site, y = mean_conc, fill = site)) +
  geom_col(position = position_dodge(0.6), width = 0.5, color = "black") +
  geom_errorbar(aes(ymin = mean_conc, ymax = mean_conc + sd_conc),
                position = position_dodge(0.6), width = 0.2) +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    y = NULL, x = NULL,
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20) +
  theme(legend.position = "none",
        axis.text.x = element_blank())

# -- JULY: Xanthophylls
p3 <- summary_data %>%
  filter(month == "July", pigment == "Diatoxanthin") %>%
  ggplot(aes(x =site, y = mean_conc, fill = site)) +
  geom_col(position = position_dodge(0.6), width = 0.5, color = "black") +
  geom_errorbar(aes(ymin = mean_conc, ymax = mean_conc + sd_conc),
                position = position_dodge(0.6), width = 0.2) +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    y = NULL, x = NULL,
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20)+
  theme(
    legend.position = "none",
    axis.text.x = element_blank())

# -- SEPTEMBER: Chlorophyll a
p4 <- summary_data %>%
  filter(month == "September", pigment == "Chlorophyll a") %>%
  ggplot(aes(x =site, y = mean_conc, fill = site)) +
  geom_col(width = 0.6, color = "black") +
  geom_errorbar(aes(ymin = mean_conc, ymax = mean_conc + sd_conc),
                width = 0.2) +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    title = "September",
    y = "Conc. (µg g⁻¹)", x = "Chlorophyll a",
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20) +
  theme(
    legend.position = "none",
        axis.text.x = element_blank(),
        plot.title = element_text(size = 14))

# -- SEPTEMBER: Xanthophylls
p5 <- summary_data %>%
  filter(month == "September", pigment == "Diadinoxanthin") %>%
  ggplot(aes(x =site, y = mean_conc, fill = site)) +
  geom_col(position = position_dodge(0.6), width = 0.5, color = "black") +
  geom_errorbar(aes(ymin = mean_conc, ymax = mean_conc + sd_conc),
                position = position_dodge(0.6), width = 0.2) +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    y = NULL, x = "Diadinoxanthin",
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20) +
  theme(legend.position = "none")+
  theme(legend.position = "bottom",
        axis.text.x = element_blank())

# -- SEPTEMBER: Xanthophylls
p6 <- summary_data %>%
  filter(month == "September", pigment == "Diatoxanthin") %>%
  ggplot(aes(x =site, y = mean_conc, fill = site)) +
  geom_col(position = position_dodge(0.6), width = 0.5, color = "black") +
  geom_errorbar(aes(ymin = mean_conc, ymax = mean_conc + sd_conc),
                position = position_dodge(0.6), width = 0.2) +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    y = NULL, x = "Diatoxanthin",
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20)+
  theme(legend.position = "none",
        axis.text.x = element_blank())

# Combine plots
combined_plot <- (p1 | p2 | p3) /  (p4 | p5 | p6)

# Save to output
ggsave(
  filename = "output/plots/pigment_concentrations.jpg",
  plot = combined_plot,
  width = 10,
  height = 6,
  dpi = 300
)

# plotting ratio
p7 <- pigment_wide %>% 
  filter(month == "July") %>%
  ggplot(aes(x =site, y = ratio_chl_ddx, fill = site)) +
  geom_col(position = position_dodge(0.6), width = 0.5, color = "black") +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    title = "July",
    y = "Ratio", x = NULL,
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20)+
  theme(
    legend.position = "none",
        axis.text.x = element_blank(),
        plot.title = element_text(size = 14))

p8 <- pigment_wide %>% 
  filter(month == "July") %>%
  ggplot(aes(x =site, y = ratio_chl_dtx, fill = site)) +
  geom_col(position = position_dodge(0.6), width = 0.5, color = "black") +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    y = NULL, x = NULL,
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20)+
  theme(legend.position = "none",
        axis.text.x = element_blank())

p9 <- pigment_wide %>% 
  filter(month == "July") %>%
  ggplot(aes(x =site, y = ratio_chl_sum, fill = site)) +
  geom_col(position = position_dodge(0.6), width = 0.5, color = "black") +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    y = NULL, x = NULL,
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20)+
  theme(
    legend.position = "none",
    axis.text.x = element_blank())

p10 <- pigment_wide %>% 
  filter(month == "September") %>%
  ggplot(aes(x =site, y = ratio_chl_ddx, fill = site)) +
  geom_col(position = position_dodge(0.6), width = 0.5, color = "black") +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    title = "September",
    y = "Ratio", x = "Diadinoxanthin / Chl a",
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20)+
  theme(legend.position = "none",
        axis.text.x = element_blank(),
        plot.title = element_text(size = 14))

p11 <- pigment_wide %>% 
  filter(month == "September") %>%
  ggplot(aes(x =site, y = ratio_chl_dtx, fill = site)) +
  geom_col(position = position_dodge(0.6), width = 0.5, color = "black") +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    y = NULL, x = "Diatoxanthin / Chl a",
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20)+
  theme(legend.position = "bottom",
        axis.text.x = element_blank())

p12 <- pigment_wide %>% 
  filter(month == "September") %>%
  ggplot(aes(x =site, y = ratio_chl_sum, fill = site)) +
  geom_col(position = position_dodge(0.6), width = 0.5, color = "black") +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    y = NULL, x = "(Ddx + Dtx) / Chl a",
    color = "Site", fill = "Site") +
  theme_minimal(base_size = 20)+
  theme(legend.position = "none",
    axis.text.x = element_blank())

# Combine and save
combined_ratios <- (p7 | p8 | p9) / (p10 | p11 | p12)

ggsave(
  filename = "output/plots/pigment_ratios.jpg",
  plot = combined_ratios,
  width = 10,
  height = 6,
  dpi = 300
)
