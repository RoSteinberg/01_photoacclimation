library(vegan)
library(factoextra)
library(ggrepel)

pca_data <- data_lc |>
  select(Site, Month, PAR, FvFm, Y_II, NPQ, rETR) |>
  drop_na()

pca_result <- prcomp(pca_data |> select(-Site, -Month), scale. = TRUE)

pca_coords <- as_tibble(pca_result$x) |> bind_cols(pca_data |> select(Site, Month))

loadings <- as_tibble(pca_result$rotation[, 1:2], rownames = "Variable") |>
  mutate(x = PC1 * 3, y = PC2 * 3)

p <- ggplot(pca_coords, aes(x = PC1, y = PC2, color = Site)) +
  geom_point(size = 3, alpha = 0.8) +
  stat_ellipse(aes(group = Site), type = "norm", linetype = "dashed", level = 0.95) +
  stat_summary(aes(group = Site), fun = mean, geom = "point", size = 3, shape = 1) +
  geom_segment(data = loadings, aes(x = 0, y = 0, xend = x, yend = y),
               inherit.aes = FALSE, arrow = arrow(length = unit(0.2, "cm")), color = "gray30") +
  geom_text_repel(data = loadings, aes(x = x, y = y, label = Variable),
                  inherit.aes = FALSE, size = 5, color = "black") +
  facet_wrap(~ Month) +
  theme_minimal(base_size = 20) +
  theme(legend.position = "bottom") +
  scale_color_brewer(palette = "Dark2") +
  scale_fill_brewer(palette = "Dark2")

ggsave("output/plots/pca_facet_month_2.jpg", plot = p, width = 10, height = 6, dpi = 300)

dist_matrix <- dist(scale(pca_data |> select(FvFm, Y_II, NPQ, rETR)))
perma_result <- adonis2(dist_matrix ~ Site * Month, data = pca_data, permutations = 999)

write.table(as.data.frame(perma_result), "output/reports/permanova_results_2.txt", sep = "\t", quote = FALSE)
