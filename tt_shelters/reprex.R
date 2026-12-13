# install.packages(c("tidyverse", "maps", "ggrepel", "scales"))
# Requires ggplot2 >= 3.5.0 for inside legend placement
library(tidyverse)
library(maps)
library(ggrepel)
library(scales)

shelter <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-08/shelter_lifesaving.csv",
  show_col_types = FALSE
)

centers <- tibble(
  state  = state.name,
  lon    = state.center$x,
  lat    = state.center$y,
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
top3    <- slice_max(bubbles, gap, n = 3)

ggplot() +
  geom_polygon(
    data = outline, aes(long, lat, group = group),
    fill = "#F3F1EC", colour = "white", linewidth = 0.3
  ) +
  geom_point(
    data = filter(bubbles, gap == 0),
    aes(lon, lat, fill = region),
    shape = 21, size = 2.2, colour = "white", stroke = 0.6
  ) +
  geom_point(
    data = filter(bubbles, gap > 0),
    aes(lon, lat, size = gap, fill = region),
    shape = 21, colour = "white", stroke = 0.5, alpha = 0.85
  ) +
  geom_label_repel(
    data = top3,
    aes(lon, lat, label = paste0(state, "\n", comma(gap))),
    size = 3.2, lineheight = 0.95, fill = alpha("white", 0.9),
    label.size = 0, box.padding = 0.7, point.padding = 0.3,
    segment.colour = "grey50", segment.size = 0.3,
    min.segment.length = 0, seed = 42
  ) +
  scale_size_area(
    name     = "Dogs and cats needed",
    max_size = 18,
    limits   = c(0, 80000),
    breaks   = c(5000, 20000, 50000),
    labels   = comma
  ) +
  scale_fill_manual(
    name   = "Census region",
    values = c(Northeast = "#E0A96D", South = "#9D7BA0",
               `North Central` = "#7FA58A", West = "#6F95B5"),
    drop = FALSE
  ) +
  guides(
    fill = guide_legend(order = 1, override.aes = list(size = 4), title.position = "top"),
    size = guide_legend(order = 2, override.aes = list(fill = "grey70"), title.position = "top")
  ) +
  coord_quickmap(xlim = c(-125, -66), ylim = c(24, 50)) +
  labs(
    title    = "Texas and California hold a third of the national no-kill gap",
    subtitle = "Dogs and cats each state's shelters would need to save to reach a 90% save rate, 2025",
    caption  = paste(
      "Circle area is proportional to the gap. Small dots mark states with no gap.",
      "Idaho, Montana, North Dakota and Wyoming are upper bounds (fewer than 50). Bubble positions are approximate.",
      "Data: Best Friends Animal Society, compiled by Moe Kahok (CC BY 4.0). TidyTuesday 2026-12-08."
    ),
    alt = "Map of the continental US with bubbles sized by each state's no-kill gap. Texas, California and North Carolina have the largest gaps."
  ) +
  theme_void(base_size = 11) +
  theme(
    plot.title      = element_text(face = "bold", size = 17, hjust = 0, colour = "grey10",
                                   margin = margin(b = 4)),
    plot.subtitle   = element_text(size = 10.5, hjust = 0, colour = "grey30", lineheight = 1.1,
                                   margin = margin(b = 10)),
    plot.caption    = element_text(size = 7.5, colour = "grey45", hjust = 0, lineheight = 1.15,
                                   margin = margin(t = 12)),
    plot.margin     = margin(14, 14, 10, 14),
    plot.background = element_rect(fill = "white", colour = NA),
    legend.position          = "inside",
    legend.position.inside   = c(0.01, 0.03),
    legend.justification     = c(0, 0),
    legend.box              = "horizontal",
    legend.background        = element_rect(fill = alpha("white", 0.85), colour = NA),
    legend.title             = element_text(size = 9, face = "bold", colour = "grey20"),
    legend.text              = element_text(size = 8, colour = "grey30"),
    legend.key.height        = unit(0.35, "cm"),
    legend.spacing.x         = unit(0.6, "cm")
  )