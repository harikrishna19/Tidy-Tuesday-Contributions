library(showtext)   # install.packages(c("showtext", "sysfonts")) if needed

font_add_google("Pirata One", "pirata")     # titles
font_add_google("IM Fell English", "fell")  # subtitles and body
font_add_google("Cinzel", "cinzel")         # labels and axes
showtext_auto()

parchment <- "#f4e8cf"
ink       <- "#3b2a1a"
gold      <- "#b8860b"
sea       <- "#d9c9a3"

theme_treasure <- function() {
  theme_minimal(base_family = "fell", base_size = 12) +
    theme(
      plot.background   = element_rect(fill = parchment, colour = NA),
      panel.background  = element_rect(fill = parchment, colour = NA),
      panel.grid.major  = element_line(colour = sea, linewidth = 0.3),
      panel.grid.minor  = element_blank(),
      plot.title        = element_text(family = "pirata", size = 22, colour = ink),
      plot.subtitle     = element_text(family = "fell", face = "italic", size = 12, colour = ink),
      plot.caption      = element_text(family = "fell", size = 9, colour = "grey30", hjust = 1),
      axis.text         = element_text(family = "cinzel", colour = ink),
      axis.title        = element_text(family = "cinzel", colour = ink),
      legend.text       = element_text(family = "fell", colour = ink),
      legend.title      = element_text(family = "cinzel", colour = ink)
    )
}
uk <- ne_countries(scale = "medium", returnclass = "sf") |>
  filter(admin == "United Kingdom")

p_map <- ggplot() +
  geom_sf(data = uk, fill = "#e8d5a3", colour = "#6b4f2a", linewidth = 0.3) +
  geom_point(data = map_data, aes(lon, lat, size = total, colour = direction), alpha = 0.8) +
  geom_text(
    data = slice_max(map_data, total, n = 6),
    aes(lon, lat, label = Area),
    family = "cinzel", size = 2.8, colour = ink, nudge_y = 0.35, check_overlap = TRUE
  ) +
  scale_colour_manual(
    values = c(Rising = "#3a7d44", Falling = "#8b2e2e", Stable = gold),
    name = "Trend"
  ) +
  scale_size_area(max_size = 16, name = "Total finds") +
  coord_sf(xlim = c(-8.5, 2), ylim = c(49.8, 59)) +
  labs(title = "Where the treasure turns up") +
  theme_treasure() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    plot.title = element_text(family = "pirata", size = 20, colour = ink)
  )

yearly <- treasure |>
  group_by(Year) |>
  summarise(finds = sum(n, na.rm = TRUE), .groups = "drop")

p_year <- ggplot(yearly, aes(Year, finds)) +
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = 0, ymax = Inf,
           fill = sea, alpha = 0.6) +
  geom_col(fill = gold, width = 0.8) +
  annotate("text", x = 2020.5, y = max(yearly$finds) * 0.95,
           label = "COVID-19\nlockdowns", family = "fell", size = 3.2, colour = ink) +
  labs(
    title = "Reported finds per year",
    subtitle = "2009–2011 not available; 2025 provisional",
    x = NULL, y = "Finds"
  ) +
  theme_treasure()

p_trend <- trend |>
  slice_max(change, n = 6) |>
  bind_rows(slice_min(trend, change, n = 6)) |>
  mutate(direction = if_else(change > 0, "Rising", "Falling")) |>
  ggplot(aes(change, fct_reorder(Area, change), fill = direction)) +
  geom_col() +
  scale_fill_manual(values = c(Rising = "#3a7d44", Falling = "#8b2e2e"), guide = "none") +
  labs(
    title = "Biggest shifts in average yearly finds",
    subtitle = "2022–2025 vs 2012–2019",
    x = "Change in average finds per year", y = NULL
  ) +
  theme_treasure()

(p_map | (p_year / p_trend)) +
  plot_annotation(
    title = "The Treasure Chronicle",
    subtitle = "Reported treasure finds in England, Wales and Northern Ireland",
    caption = "Source: TidyTuesday 2026-12-22 · Map locations are approximate",
    theme = theme(
      plot.background = element_rect(fill = parchment, colour = NA),
      plot.title      = element_text(family = "pirata", size = 34, colour = ink, hjust = 0.5),
      plot.subtitle   = element_text(family = "fell", face = "italic", size = 14, colour = ink, hjust = 0.5),
      plot.caption    = element_text(family = "fell", size = 9, colour = "grey30")
    )
  )