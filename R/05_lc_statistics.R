library(flextable)
library(officer)
library(broom)
library(emmeans)

physio_data <- data_lc |>
  select(Site, Month, FvFm, rETR, Y_II, NPQ) |>
  drop_na() |>
  pivot_longer(cols = c(FvFm, rETR, Y_II, NPQ), names_to = "parameter", values_to = "value")

anova_table <- physio_data |>
  group_by(parameter) |>
  summarise(
    model = list(aov(value ~ Month * Site, data = cur_data())),
    .groups = "drop"
  ) |>
  mutate(tidy_model = map(model, broom::tidy)) |>
  unnest(tidy_model, names_sep = "_") |>
  mutate(
    Effect = tidy_model_term,
    `F Value` = round(tidy_model_statistic, 2),
    `p-value` = round(signif(tidy_model_p.value, 3),3),
    df = as.character(tidy_model_df)
  ) |>
  select(Parameter = parameter, Effect, df, `F Value`, `p-value`)

anova_ft <- flextable(anova_table) |>
  autofit() |>
  set_caption("Two-Way ANOVA: Site × Month Effects")

make_posthoc_flextable <- function(param_label) {
  model <- aov(value ~ Month * Site, data = filter(physio_data, parameter == param_label))
  posthoc <- emmeans(model, pairwise ~ Month | Site)$contrasts |>
    as_tibble() |>
    select(Site, Comparison = contrast, Difference = estimate, `p-value` = p.value) |>
    mutate(Difference = round(Difference, 2), `p-value` = round(signif(`p-value`, 3),3))
  
  flextable(posthoc) |>
    autofit() |>
    set_caption(paste0("Post-hoc: Site Comparisons for ", param_label, " by Month"))
}

doc <- read_docx() |>
  body_add_par("Statistical Report", style = "heading 1") |>
  body_add_flextable(anova_ft) |>
  body_add_par("") |>
  body_add_flextable(make_posthoc_flextable("FvFm")) |>
  body_add_par("") |>
  body_add_flextable(make_posthoc_flextable("rETR")) |>
  body_add_par("") |>
  body_add_flextable(make_posthoc_flextable("Y_II")) |>
  body_add_par("") |>
  body_add_flextable(make_posthoc_flextable("NPQ"))

print(doc, target = "output/reports/statistical_analysis.docx")
