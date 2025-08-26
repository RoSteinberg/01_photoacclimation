library(minpack.lm)
library(broom)

# Model definitions
jassby_model <- function(PAR, alpha, rETRmax) {
  rETRmax * tanh(alpha * PAR / rETRmax)
}

platt_model <- function(PAR, alpha, rETRmax, beta) {
  rETRmax * (1 - exp(-alpha * PAR / rETRmax)) * exp(-beta * PAR / rETRmax)
}

filter_valid <- function(df) {
  df <- drop_na(df, PAR, rETR)
  if (nrow(df) < 4 || n_distinct(df$PAR) < 3 || all(df$rETR == 0)) return(NULL)
  df
}

fit_models <- function(df) {
  df <- filter_valid(df)
  if (is.null(df)) return(NULL)
  
  tryCatch({
    start_alpha <- diff(range(df$rETR, na.rm = TRUE)) / (max(df$PAR, na.rm = TRUE) + 1)
    start_rETRmax <- max(df$rETR, na.rm = TRUE)
    
    fit_jassby <- nlsLM(
      rETR ~ jassby_model(PAR, alpha, rETRmax), data = df,
      start = list(alpha = start_alpha, rETRmax = start_rETRmax),
      lower = c(0, 0), upper = c(10, 1e5)
    )
    
    fit_platt <- nlsLM(
      rETR ~ platt_model(PAR, alpha, rETRmax, beta), data = df,
      start = list(alpha = start_alpha, rETRmax = start_rETRmax, beta = 0.01),
      lower = c(0, 0, 0), upper = c(10, 1e5, 1)
    )
    
    params_jassby <- tidy(fit_jassby) |> mutate(model = "Jassby")
    params_platt <- tidy(fit_platt)   |> mutate(model = "Platt")
    
    ik_calc <- function(params, model_name) {
      alpha <- params$estimate[params$term == "alpha"]
      rETRmax <- params$estimate[params$term == "rETRmax"]
      tibble(term = "Ik", estimate = rETRmax / alpha, model = model_name)
    }
    
    params_jassby <- bind_rows(params_jassby, ik_calc(params_jassby, "Jassby"))
    params_platt  <- bind_rows(params_platt,  ik_calc(params_platt, "Platt"))
    
    list(params = bind_rows(params_jassby, params_platt))
  }, error = function(e) NULL)
}

results_raw <- data_lc |>
  group_by(Site, Month, Replicate) |>
  nest() |>
  mutate(fit_data = map(data, fit_models)) |>
  filter(!map_lgl(fit_data, is.null)) |>
  mutate(params = map(fit_data, "params")) |>
  unnest(params) |>
  select(-data, -fit_data)

saveRDS(results_raw, "output/results_raw.rds")

summary_table <- results_raw |>
  filter((model == "Platt" & term %in% c("alpha", "rETRmax", "Ik", "beta")) |
           (model == "Jassby" & term %in% c("alpha", "rETRmax", "Ik"))) |>
  group_by(Site, Month, model, term) |>
  summarise(mean = mean(estimate, na.rm = TRUE), sd = sd(estimate, na.rm = TRUE), .groups = "drop")

saveRDS(summary_table, "output/summary_table.rds")

