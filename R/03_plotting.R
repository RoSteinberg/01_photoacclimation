summary_table <- readRDS("output/summary_table.rds")

# --- Plot Fitted parameter by Jassby and Platt

plot_fitted_parameters <- function(model_name) {
  p <- summary_table |>
    filter(model == model_name) |>
    ggplot(aes(x = Site, y = mean, fill = term)) +
    geom_col(position = position_dodge(0.8), alpha = 0.8, color = 'black') +
    geom_errorbar(aes(ymin = mean, ymax = mean + sd), width = 0.2,
                  position = position_dodge(0.8)) +
    facet_grid(term ~ Month, scales = "free_y") +
    theme_minimal(base_size = 20) +
    theme(legend.position = "bottom") +
    labs(
      y = "Estimated value") +
    scale_fill_brewer(palette = "Dark2")
  
  ggsave(paste0("output/plots/", model_name, "_parameters.jpg"), plot = p, width = 10, height = 6, dpi = 300)
}

plot_fitted_parameters("Jassby")
plot_fitted_parameters("Platt")

# --- Functional parameter curves --------------------------------------
plot_functional_vs_PAR <- function(df, param, title) {
  p <- df |>
    filter(!is.na(.data[[param]])) |>
    group_by(Site, Month, PAR) |>
    summarise(
      mean_value = mean(.data[[param]], na.rm = TRUE),
      sd_value = sd(.data[[param]], na.rm = TRUE),
      .groups = "drop"
    ) |>
    ggplot(aes(x = PAR, y = mean_value, color = Site)) +
    geom_line(linewidth = 1.1) +
    geom_ribbon(aes(ymin = mean_value - sd_value, ymax = mean_value + sd_value,
                    fill = Site), alpha = 0.1, color = NA) +
    facet_wrap(~ Month) +
    theme_minimal(base_size = 20) +
    theme(legend.position = "bottom") +
    labs(
      x = "PAR (µmol m⁻² s⁻¹)", y = param,
      color = "Site", fill = "Site"
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_fill_brewer(palette = "Dark2")
  
  ggsave(paste0("output/plots/", param, "_vs_PAR.jpg"), plot = p, width = 10, height = 6, dpi = 300)
}

plot_functional_vs_PAR(data_lc, "rETR")
plot_functional_vs_PAR(data_lc, "Y_II")
plot_functional_vs_PAR(data_lc, "NPQ")
plot_functional_vs_PAR(data_lc, "FvFm")

summary_lc <- data_lc %>%
  group_by(Site, Month, PAR) %>%
  summarise(across(FvFm:NPQ, 
                   list(mean = ~round(mean(.x, na.rm = TRUE), 3),
                        sd   = ~round(sd(.x, na.rm = TRUE), 3)),
                   .names = "{.col}_{.fn}"))
print(summary_lc)
#Save as CSV
write.csv(summary_lc, "output/reports/lightcurve_summary.csv", row.names = FALSE)

fvfm <- summary_lc %>%
  group_by(Site, Month) %>%
  summarise(mean = mean(FvFm_mean),
            sd = mean(FvFm_sd))

write.csv(fvfm, "output/reports/fvfm_summary.csv", row.names = FALSE)

# Plot: Mittelwert ± SD
fvfm_plot <- 
  ggplot(fvfm, aes(x = Month, y = mean, fill = Site)) +
  geom_col(position = position_dodge(width = 0.9)) +
  geom_errorbar(aes(ymin = mean - sd,
                    ymax = mean + sd, color = Site),
                position = position_dodge(width = 0.9),
                width = 0.9, linewidth = 2, alpha = 0.3) +
  labs(x = "", y = "FvFm", color = "Site", fill = "Site") +
  theme_minimal(base_size = 20) +
  theme(legend.position = "bottom") +
  scale_color_brewer(palette = "Dark2") +
  scale_fill_brewer(palette = "Dark2")

ggsave(paste0("output/plots/","fvfm_plot.jpg"), plot = fvfm_plot, width = 10, height = 6, dpi = 300)