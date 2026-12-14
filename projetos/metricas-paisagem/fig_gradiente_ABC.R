# Figure A-C: sites along the forest cover gradient (A) and forest configuration (B, C)
# Needs the object "composition" from analise_perfil_paisagens.R (Steps 1-2)

library(patchwork) # install.packages("patchwork")

### Shared color scale: forest cover (%) ----
# CHANGED: the same gradient means the same forest cover in A, B and C,
# so the three panels share one legend
cover_scale <- scale_fill_gradient(
  name = "Forest cover (%)",
  low = "#E5F5E0",
  high = "#006D2C",
  limits = c(0, 100),
  breaks = seq(0, 100, 25),
  # CHANGED: tall, thin color bar, with the title above it
  guide = guide_colorbar(title.position = "top",
                         barheight = unit(6, "cm"),
                         barwidth = unit(0.4, "cm"))
)

### Fig 1 (A) - Distribution of sites along the forest cover gradient ----
fig1 <- composition %>%
  distinct(id_unique, forest_bin) %>%
  # CHANGED: color of each bar = middle of its forest cover class (5, 15, ..., 95%)
  mutate(bin_mid = (as.numeric(forest_bin) - 1) * 10 + 5) %>%
  ggplot(aes(x = forest_bin)) +
  geom_bar(
    aes(fill = bin_mid),
    color = "black",
    linewidth = 0.5
  ) +
  cover_scale +
  labs(
    x = "Forest cover class (%)",
    y = "Number of sampling sites"
  ) +
  theme_classic() +
  theme(
    axis.title.x = element_text(size = 10, family = "arial"),
    axis.title.y = element_text(size = 10, family = "arial"),
    axis.text.x = element_text(size = 8, family = "arial"),
    axis.text.y = element_text(size = 8, family = "arial")
  )

fig1

### Fig 4 (B and C) - Forest configuration along the gradient ----
forest_config <- composition %>%
  filter(class_name == "Forest")

# CHANGED: points colored by forest cover with the same scale as A;
# shape 21 = circle with a thin grey outline, so pale points (low cover) stay visible
config_plot <- function(var, y_title){
  forest_config %>%
    ggplot(aes(x = forest_cover, y = {{ var }})) +
    geom_point(aes(fill = forest_cover), shape = 21, color = "grey40",
               stroke = 0.15, size = 1.3, alpha = 0.8) +
    geom_smooth(method = "loess", se = TRUE, color = "grey20", linewidth = 0.8) +
    cover_scale +
    labs(x = "Forest cover (%)", y = y_title) +
    theme_classic() +
    theme(
      axis.title.x = element_text(size = 10, family = "arial"),
      axis.title.y = element_text(size = 10, family = "arial"),
      axis.text.x = element_text(size = 8, family = "arial"),
      axis.text.y = element_text(size = 8, family = "arial")
    )
}

fig4a <- config_plot(ed, "Edge density (m/ha)")
fig4b <- config_plot(np, "Number of forest patches")

### Combined figure: A on top, B and C below, one legend ----
fig_combined <- fig1 / (fig4a | fig4b) +
  plot_annotation(tag_levels = "A") +
  plot_layout(guides = "collect") &   # identical scales -> one legend for the whole figure
  theme(plot.tag = element_text(size = 12, face = "bold", family = "arial"),
        legend.position = "right",           # CHANGED: legend on the right of the whole figure
        legend.justification = "center",     # vertically centred
        legend.title = element_text(size = 9, family = "arial"),
        legend.text = element_text(size = 8, family = "arial"))
fig_combined

ggsave("./Results/Figures/fig_combined.png", fig_combined, width = 9, height = 7, dpi = 300, bg = "white")
