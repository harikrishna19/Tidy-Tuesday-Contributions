library(tidyverse)
library(showtext)
library(rnaturalearth)
library(scales)
library(ggrepel)

font_add_google("Pirata One", "pirata")
font_add_google("IM Fell English", "fell")
font_add_google("Cinzel", "cinzel")
showtext_auto()
showtext_opts(dpi = 300)

# Palette
parchment <- "#f4e8cf"
ink       <- "#3b2a1a"
gold      <- "#b8860b"
sea       <- "#d9c9a3"
land      <- "#e8d5a3"
border    <- "#6b4f2a"
frame     <- "#5a3d1e"
red       <- "#b2213a"
rising    <- "#4f7a3a"
falling   <- "#9b2d2d"

# One type scale in points, shared by every text element
pt_title <- 54
pt_sub   <- 26
pt_body  <- 18
pt_small <- 15
mm_body  <- pt_body / .pt

# One box style for every label, legend and stats panel
box_r   <- unit(0.15, "lines")
box_pad <- unit(0.6, "lines")
box_lw  <- 0.4

theme_treasure <- function() {
  theme_minimal(base_family = "fell", base_size = pt_body) +
    theme(
      plot.background   = element_rect(fill = parchment, colour = NA),
      panel.background  = element_rect(fill = parchment, colour = NA),
      panel.grid.major  = element_line(colour = sea, linewidth = 0.3),
      panel.grid.minor  = element_blank(),
      plot.title        = element_text(family = "pirata", size = pt_title, colour = ink),
      plot.subtitle     = element_text(family = "fell", face = "italic", size = pt_sub, colour = ink),
      plot.caption      = element_text(family = "fell", size = pt_small, colour = "grey30", hjust = 0),
      axis.text         = element_text(family = "cinzel", size = pt_small, colour = ink),
      axis.title        = element_text(family = "cinzel", size = pt_body, colour = ink),
      legend.text       = element_text(family = "fell", size = pt_body, colour = ink),
      legend.title      = element_text(family = "cinzel", size = pt_body, colour = ink)
    )
}

# Data
treasure <- readr::read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-22/treasure.csv"
)

totals <- treasure |>
  group_by(Area, Country) |>
  summarise(total = sum(n, na.rm = TRUE), .groups = "drop")

trend <- treasure |>
  filter(Year %in% c(2012:2019, 2022:2025)) |>
  mutate(period = if_else(Year <= 2019, "pre", "post")) |>
  group_by(Area, period) |>
  summarise(avg = mean(n, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = period, values_from = avg) |>
  filter(pre >= 2) |>
  mutate(change = post - pre)

uk <- ne_countries(scale = "medium", returnclass = "sf") |>
  filter(admin == "United Kingdom")

yearly <- treasure |>
  group_by(Year) |>
  summarise(finds = sum(n, na.rm = TRUE), .groups = "drop")

f <- function(y) yearly$finds[yearly$Year == y]

total_finds   <- sum(treasure$n, na.rm = TRUE)
england_share <- sum(treasure$n[treasure$Country == "England"], na.rm = TRUE) / total_finds
early_avg     <- mean(yearly$finds[yearly$Year %in% 1998:2002])
top_area      <- slice_max(totals, total, n = 1)
rise          <- slice_max(trend, change, n = 1)
fall          <- slice_min(trend, change, n = 1)

# Plain text only: IM Fell has no arrow glyph, so "to" replaces "→"
stats_text <- paste0(
  "KEY NUMBERS\n",
  "Total finds: ", comma(total_finds), "\n",
  "England: ", percent(england_share, accuracy = 1), "\n",
  "Most finds: ", top_area$Area, " (", comma(top_area$total), ")\n",
  "Yearly: ~", round(early_avg), " to ", comma(f(2025)), "*\n",
  "COVID: ", comma(f(2019)), " to ", comma(f(2020)), " (2019–20)\n",
  "Rising: ", rise$Area, " (+", round(rise$change), "/yr)\n",
  "Falling: ", fall$Area, " (", round(fall$change), "/yr)"
)

places <- tribble(
  ~Area,                               ~lat,   ~lon,
  "Norfolk",                           52.6,    1.0,
  "Suffolk",                           52.2,    1.0,
  "Essex",                             51.8,    0.5,
  "Hampshire",                         51.05,  -1.3,
  "Kent",                              51.2,    0.9,
  "Lincolnshire",                      53.1,   -0.4,
  "Lincolnshire, North and North East", 53.6,  -0.3,
  "Yorkshire, North",                  54.2,   -1.4,
  "Yorkshire, East",                   54.0,   -0.5,
  "Wiltshire and Swindon",             51.4,   -1.9,
  "Dorset",                            50.8,   -2.3,
  "Oxfordshire",                       51.8,   -1.3,
  "Somerset",                          51.1,   -2.8,
  "Buckinghamshire and Milton Keynes", 51.9,   -0.8,
  "Cambridgeshire and Peterborough",   52.4,   -0.1,
  "Devon",                             50.7,   -3.7,
  "Shropshire",                        52.6,   -2.7,
  "Isle of Wight",                     50.7,   -1.3,
  "Cornwall",                          50.3,   -4.9,
  "Sussex",                            50.9,   -0.3,
  "Gloucestershire",                   51.8,   -2.2,
  "Bristol",                           51.45,  -2.6,
  "London",                            51.5,   -0.1,
  "Cumbria",                           54.6,   -2.9,
  "Durham",                            54.8,   -1.6,
  "Cardiff",                           51.48,  -3.18
)

map_data <- totals |>
  inner_join(places, by = "Area") |>
  left_join(trend |> select(Area, change), by = "Area") |>
  mutate(direction = case_when(
    change > 5  ~ "Rising",
    change < -5 ~ "Falling",
    TRUE        ~ "Stable"
  ))

labels_data <- slice_max(map_data, total, n = 8) |>
  mutate(lab = paste0(Area, " · ", comma(total)))

trail  <- slice_max(map_data, total, n = 6) |> arrange(lon)
x_spot <- slice_max(map_data, total, n = 1)

cx <- 1.9; cy <- 50.4; r <- 0.35
compass <- tibble(
  x = c(cx, cx, cx - r, cx), y = c(cy, cy, cy, cy - r),
  xend = c(cx, cx, cx + r, cx), yend = c(cy + r, cy - r, cy, cy + r)
)

caption_text <- paste0(
  "Trend = average finds per year, 2022–25 vs 2012–19. ",
  "Data: UK Government, Reported Treasure Finds, via TidyTuesday (2026-12-22).\n",
  "*2025 provisional. Map locations are approximate area centroids."
)

p <- ggplot() +
  geom_sf(data = uk, fill = land, colour = border, linewidth = 0.4) +
  annotate("text", x = -8.3, y = 50.3, label = "Celtic Sea", family = "fell",
           fontface = "italic", size = mm_body, colour = border) +
  annotate("text", x = -5.6, y = 53.0, label = "Irish Sea", family = "fell",
           fontface = "italic", size = mm_body, colour = border) +
  annotate("text", x = 1.2, y = 54.8, label = "North Sea", family = "fell",
           fontface = "italic", size = mm_body, colour = border) +
  geom_path(data = trail, aes(lon, lat), colour = red,
            linetype = "dashed", linewidth = 0.8, alpha = 0.7) +
  geom_point(data = map_data,
             aes(lon, lat, size = total, fill = direction),
             shape = 21, colour = ink, stroke = 0.5, alpha = 0.9) +
  geom_point(data = x_spot, aes(lon, lat), shape = 4, size = 7,
             stroke = 2, colour = red) +
  geom_label_repel(
    data = labels_data, aes(lon, lat, label = lab),
    family = "cinzel", size = mm_body, colour = ink,
    fill = parchment, alpha = 0.95, linewidth = box_lw, label.r = box_r,
    label.padding = unit(0.35, "lines"),
    box.padding = 1.0, point.padding = 0.6, force = 2,
    max.overlaps = Inf, min.segment.length = 0, segment.colour = border
  ) +
  geom_segment(data = compass, aes(x = x, y = y, xend = xend, yend = yend),
               colour = ink, linewidth = 0.6) +
  annotate("text", x = cx, y = cy + r + 0.14, label = "N", family = "cinzel",
           fontface = "bold", size = mm_body, colour = ink) +
  annotate(
    "label", x = -12.9, y = 59.1, hjust = 0, vjust = 1,
    label = stats_text, family = "fell", size = mm_body, colour = ink,
    fill = parchment, linewidth = box_lw, label.r = box_r,
    label.padding = box_pad, lineheight = 1.3
  ) +
  scale_fill_manual(
    values = c(Rising = rising, Falling = falling, Stable = gold),
    name = "Trend"
  ) +
  scale_size_area(max_size = 12, name = "Total finds", breaks = c(500, 1000, 2000)) +
  guides(
    fill = guide_legend(order = 1, direction = "horizontal", nrow = 1,
                        override.aes = list(shape = 21, size = 5, colour = ink, alpha = 0.9)),
    size = guide_legend(order = 2, direction = "horizontal", nrow = 1,
                        override.aes = list(shape = 21, fill = gold, colour = ink))
  ) +
  coord_sf(xlim = c(-13, 2.5), ylim = c(49.6, 59.3), expand = FALSE, datum = NA) +
  labs(
    title = "The Treasure Chronicle",
    subtitle = "Reported treasure finds in England, Wales and Northern Ireland",
    caption = caption_text
  ) +
  theme_treasure() +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(colour = frame, fill = NA, linewidth = 1.2),
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(14, 18, 14, 18),
    plot.background = element_rect(fill = parchment, colour = frame, linewidth = 6),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.title = element_text(family = "pirata", size = pt_title, colour = ink,
                              hjust = 0, margin = margin(b = 4)),
    plot.subtitle = element_text(family = "fell", face = "italic", size = pt_sub,
                                 colour = ink, hjust = 0, margin = margin(b = 10)),
    plot.caption = element_text(family = "fell", size = pt_small, colour = "grey30",
                                hjust = 0, lineheight = 1.2, margin = margin(t = 12)),
    legend.position = "bottom",
    legend.box = "horizontal",
    legend.box.just = "left",
    legend.justification = "left",
    legend.direction = "horizontal",
    legend.spacing.x = unit(1.5, "lines"),
    legend.background = element_rect(fill = parchment, colour = border, linewidth = box_lw),
    legend.key = element_rect(fill = parchment, colour = NA),
    legend.margin = margin(6, 10, 6, 10),
    legend.text = element_text(family = "fell", size = pt_body, colour = ink),
    legend.title = element_text(family = "cinzel", size = pt_body, colour = ink)
  )

ggsave("treasure_chronicle.png", p, width = 10, height = 15, dpi = 300)