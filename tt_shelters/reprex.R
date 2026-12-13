# install.packages(c("tidyverse", "maps", "ggrepel", "scales"))
library(tidyverse)
library(maps)
library(ggrepel)
library(scales)

shelter <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-08/shelter_lifesaving.csv",
  show_col_types = FALSE
)

# Approximate state centres (continental US), plus DC added by hand
centers <- tibble(
  state = state.name,
  lon   = state.center$x,
  lat   = state.center$y,
  region = as.character(state.region)
) |>
  filter(!state %in% c("Alaska", "Hawaii")) |>
  bind_rows(tibble(state = "District of Columbia", lon = -77.03, lat = 38.90,
                   region = "South"))

bubbles <- shelter |>
  left_join(centers, by = "state") |>
  filter(!is.na(lon)) |>
  mutate(region = factor(region, levels = c("Northeast", "South", "North Central", "West")))

outline <- map_data("state")

ggplot() +
  geom_polygon(
    data = outline, aes(long, lat, group = group),
    fill = "grey95", colour = "grey75", linewidth = 0.25
  ) +
  # States with no gap: small fixed-size dot, since size 0 would be invisible
  geom_point(
    data = filter(bubbles, gap == 0),
    aes(lon, lat, fill = region),
    shape = 21, size = 2.5, colour = "grey20", stroke = 0.3
  ) +
  geom_point(
    data = filter(bubbles, gap > 0),
    aes(lon, lat, size = gap, fill = region),
    shape = 21, colour = "grey20", stroke = 0.3, alpha = 0.75
  ) +
  geom_label_repel(
    data = slice_max(bubbles, gap, n = 5),
    aes(lon, lat, label = paste0(state, "\n", comma(gap))),
    size = 3, fill = "white", label.size = 0, min.segment.length = 0,
    lineheight = 0.9
  ) +
  scale_size_area(
    name     = "Dogs and cats needed",
    max_size = 16,
    limits   = c(0, 80000),
    breaks   = c(5000, 20000, 50000),
    labels   = comma
  ) +
  scale_fill_manual(
    name   = "Census region",
    values = c(Northeast = "#D9A66B", South = "#A98FA5",
               `North Central` = "#8FA98F", West = "#7F9BB0"),
    drop = FALSE
  ) +
  guides(
    fill = guide_legend(order = 1, override.aes = list(size = 4)),
    size = guide_legend(order = 2, override.aes = list(fill = "grey60"))
  ) +
  coord_quickmap(xlim = c(-125, -66), ylim = c(24, 50)) +
  labs(
    title    = "Dogs and cats needed for every shelter to reach a 90% save rate",
    subtitle = "No-kill gap by state, 2025",
    caption  = "Bubbles placed at approximate state centres. States with a zero gap shown as small dots. Source: Best Friends Animal Society (compiled by Moe Kahok), via TidyTuesday 2026-12-08."
  ) +
  theme_void() +
  theme(
    plot.title       = element_text(face = "bold", size = 15, hjust = 0.5),
    plot.subtitle    = element_text(size = 11, hjust = 0.5, margin = margin(b = 8)),
    plot.caption     = element_text(size = 8, colour = "grey40", hjust = 0.5),
    legend.position  = "top",
    legend.box      = "horizontal",
    plot.margin      = margin(10, 10, 10, 10),
    plot.background  = element_rect(fill = "white", colour = NA)
  )