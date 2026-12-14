# Figure A-C: sampling sites along the forest cover gradient (A)
# and forest configuration (B: edge density, C: number of forest patches)
# Input: ./Results/lsm.csv (one row per site and class; output of metricas_paisagem.R)

library(tidyverse)
library(patchwork) # install.packages("patchwork")

dir_output <- "./Results"
dir.create(file.path(dir_output, "Figures"), showWarnings = FALSE, recursive = TRUE)

## Step 1 - Loading data ----

lsm <- read_csv("./Results/lsm.csv")
glimpse(lsm)

# Class names (reclassification of metricas_paisagem.R)
class_names <- tibble(
  class = c(1, 3, 4, 2, 5),
  class_name = c("Forest", "Farming", "Non vegetated", "Herbaceous or Shrubby Vegetation", "Water")
) %>%
  mutate(class_name = factor(class_name, levels = class_name)) # stack order of the figures

## Step 2 - Site table: one row per site and class (absent class = 0%) ----

sites <- lsm %>%
  distinct(id_unique, datasetId, siteId, yearStart)

# forest cover of each site = pland of class 1
forest <- lsm %>%
  filter(class == 1) %>%
  select(id_unique, forest_cover = pland)

composition <- lsm %>%
  select(id_unique, class, pland, ed, np) %>%
  complete(id_unique, class = class_names$class, fill = list(pland = 0, ed = 0, np = 0)) %>%
  left_join(class_names, by = "class") %>%
  left_join(forest, by = "id_unique") %>%
  left_join(sites, by = "id_unique")

# check: pland of each site sums to 100
composition %>%
  group_by(id_unique) %>%
  summarise(total = sum(pland)) %>%
  summary()

# forest cover classes (10% bins)
composition <- composition %>%
  mutate(forest_bin = cut(forest_cover, breaks = seq(0, 100, 10), include.lowest = TRUE,
                          labels = paste0(seq(0, 90, 10), "-", seq(10, 100, 10))))

## Step 3 - Figure ----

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

ggsave(file.path(dir_output, "Figures", "fig_combined.png"), fig_combined, width = 9, height = 7, dpi = 300, bg = "white")
