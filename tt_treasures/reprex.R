library(showtext)   # install.packages(c("showtext", "sysfonts")) if needed

font_add_google("Pirata One", "pirata")
font_add_google("IM Fell English", "fell")
font_add_google("Cinzel", "cinzel")
showtext_auto()

parchment <- "#f4e8cf"
ink       <- "#3b2a1a"
gold      <- "#b8860b"
sea       <- "#d9c9a3"
border    <- "#6b4f2a"
frame     <- "#5a3d1e"
red       <- "#b2213a"

# One type scale in points, shared by every text element
pt_title <- 54
pt_sub   <- 26
pt_body  <- 16
pt_small <- 14
mm_body  <- pt_body / .pt   # geom text uses mm; .pt converts points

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
      plot.caption      = element_text(family = "fell", size = pt_small, colour = "grey30", hjust = 1),
      axis.text         = element_text(family = "cinzel", size = pt_small, colour = ink),
      axis.title        = element_text(family = "cinzel", size = pt_body, colour = ink),
      legend.text       = element_text(family = "fell", size = pt_body, colour = ink),
      legend.title      = element_text(family = "cinzel", size = pt_body, colour = ink)
    )
}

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

# Short lines so the panel fits in the Atlantic space
stats_text <- paste0(
  "KEY NUMBERS\n",
  "Total finds: ", comma(total_finds), "\n",
  "England: ", percent(england_share, accuracy = 1), "\n",
  "Most finds: ", top_area$Area, " (", comma(top_area$total), ")\n",
  "Yearly: ~", round(early_avg), " → ", comma(f(2025)), "*\n",
  "COVID: ", comma(f(2019)), " → ", comma(f(2020)), " (2019→20)\n",
  "Rising: ", rise$Area, " (+", round(rise$change), "/yr)\n",
  "Falling: ", fall$Area, " (", round(fall$change), "/yr)"
)

labels_data <- slice_max(map_data, total, n = 10) |>
  mutate(lab = paste0(Area, " · ", comma(total)))

trail  <- slice_max(map_data, total, n = 6) |> arrange(lon)
x_spot <- slice_max(map_data, total, n = 1)

cx <- 1.9; cy <- 50.4; r <- 0.35
compass <- tibble(
  x = c(cx, cx, cx - r, cx), y = c(cy, cy, cy, cy - r),
  xend = c(cx, cx, cx + r, cx), yend = c(cy + r, cy - r, cy, cy + r)
)

ggplot() +
  geom_sf(data = uk, fill = "#e8d5a3", colour = border, linewidth = 0.4) +
  annotate("text", x = -8.3, y = 50.3, label = "Celtic Sea", family = "fell",
           fontface = "italic", size = mm_body, colour = border) +
  annotate("text", x = -5.6, y = 54.6, label = "Irish Sea", family = "fell",
           fontface = "italic", size = mm_body, colour = border) +
  annotate("text", x = 1.2, y = 54.8, label = "North Sea", family = "fell",
           fontface = "italic", size = mm_body, colour = border) +
  geom_path(data = trail, aes(lon, lat), colour = red,
            linetype = "dashed", linewidth = 0.8) +
  geom_point(data = map_data, aes(lon, lat, size = total, colour = direction),
             alpha = 0.85) +
  geom_point(data = x_spot, aes(lon, lat), shape = 4, size = 7,
             stroke = 2, colour = red) +
  geom_label_repel(
    data = labels_data, aes(lon, lat, label = lab),
    family = "cinzel", size = mm_body, colour = ink,
    fill = parchment, linewidth = box_lw, label.r = box_r,
    box.padding = 0.9, point.padding = 0.4, max.overlaps = Inf,
    min.segment.length = 0, segment.colour = border
  ) +
  geom_segment(data = compass, aes(x = x, y = y, xend = xend, yend = yend),
               colour = ink, linewidth = 0.6) +
  annotate("text", x = cx, y = cy + r + 0.14, label = "N", family = "cinzel",
           fontface = "bold", size = mm_body, colour = ink) +
  annotate(
    "label", x = -12.9, y = 59.1, hjust = 0, vjust = 1,
    label = stats_text, family = "fell", size = 8.6, colour = ink,
    fill = parchment, linewidth = box_lw, label.r = box_r,
    label.padding = box_pad, lineheight = 1.25
  ) +
  scale_colour_manual(
    values = c(Rising = "#3a7d44", Falling = "#8b2e2e", Stable = gold),
    name = "Trend (2022–25 vs 2012–19)"
  ) +
  scale_size_area(max_size = 12, name = "Total finds") +
  coord_sf(xlim = c(-13, 2.5), ylim = c(49.6, 59.3), expand = FALSE, datum = NA) +
  labs(
    title = "The Treasure Chronicle",
    subtitle = "Reported treasure finds in England, Wales and Northern Ireland",
    caption = "Source: TidyTuesday 2026-12-22 · *2025 provisional · Map locations are approximate"
  ) +
  theme_treasure() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(10, 10, 10, 10),
    plot.background = element_rect(fill = parchment, colour = frame, linewidth = 6),
    plot.title.position = "plot",
    plot.title = element_text(family = "pirata", size = pt_title, colour = ink, hjust = 0),
    plot.subtitle = element_text(family = "fell", face = "italic", size = pt_sub, colour = ink, hjust = 0),
    plot.caption = element_text(family = "fell", size = pt_small, colour = "grey30", hjust = 1),
    legend.position = "inside",
    legend.position.inside = c(0.01, 0.02),
    legend.justification = c(0, 0),
    legend.background = element_rect(fill = parchment, colour = border, linewidth = box_lw),
    legend.key = element_rect(fill = parchment, colour = NA),
    legend.text = element_text(family = "fell", size = pt_body, colour = ink),
    legend.title = element_text(family = "cinzel", size = pt_body, colour = ink)
  )

ggsave("treasure_chronicle.png", width = 16, height = 9, dpi = 200)