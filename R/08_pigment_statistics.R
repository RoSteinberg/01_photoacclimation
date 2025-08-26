library(tidyverse)
library(broom)
library(flextable)
library(officer)
library(emmeans)

# 3. Run two-way ANOVA per pigment
anova_table <- pigment %>%
  group_by(pigment) %>%
  summarise(
    model = list(aov(Conc ~ month * site, data = cur_data())),
    .groups = "drop"
  ) %>%
  mutate(tidy_model = map(model, broom::tidy)) %>%
  unnest(tidy_model)

# 4. Format for table
anova_flex <- anova_table %>%
  mutate(
    `F Value` = round(statistic, 2),
    `p-value` = round(signif(p.value, 3),3),
    df = as.character(df)
  ) %>%
  select(pigment, term, df, `F Value`, `p-value`) %>%
  rename(Effect = term) %>%
  flextable() %>%
  set_caption("Two-Way ANOVA: Effects of Site and Month on Pigment Concentrations") %>%
  autofit()

# 5. Post-hoc (pairwise Site comparisons per month per pigment)
posthoc_tables <- pigment %>%
  group_by(pigment) %>%
  group_map(~ {
    mod <- aov(Conc ~ month * site, data = .x)
    em <- emmeans(mod, pairwise ~ month | site)
    as_tibble(em$contrasts) %>%
      mutate(pigment = pull(.y, pigment))  
  }) %>%
  bind_rows()

posthoc_flex <- posthoc_tables %>%
  select(pigment, site, Comparison = contrast, Estimate = estimate, `p-value` = p.value) %>%
  mutate(
    Estimate = round(Estimate, 2),
    `p-value` = round(signif(`p-value`, 3),3)
  ) %>%
  flextable() %>%
  set_caption("Post-hoc: Site Comparisons per Month for Each Pigment") %>%
  autofit()

# 6. Export Word report
doc <- read_docx() %>%
  body_add_par("Pigment Statistical Analysis", style = "heading 1") %>%
  body_add_par("Two-Way ANOVA", style = "heading 2") %>%
  body_add_flextable(anova_flex) %>%
  body_add_par("Post-hoc Tests", style = "heading 2") %>%
  body_add_flextable(posthoc_flex)

print(doc, target = "output/reports/pigment_statistics.docx")
