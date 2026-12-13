# install.packages(c("tidyverse", "maps", "scales"))
library(tidyverse)
library(maps)

# Data: TidyTuesday 2026-12-08, Shelter lifesaving by state in 2025
shelter <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-08/shelter_lifesaving.csv",
  show_col_types = FALSE
)

# State outlines; map_data() uses lowercase names, so convert them to match `state`
us_states <- map_data("state") |>
  mutate(state = str_to_title(region)) |>
  left_join(shelter, by = "state")

ggplot(us_states, aes(long, lat, group = group, fill = gap)) +
  geom_polygon(colour = "white", linewidth = 0.2) +
  scale_fill_viridis_c(
    name    = "Dogs and cats needed\n(no-kill gap, log scale)",
    trans   = "log1p",
    labels  = scales::comma,
    na.value = "grey90"
  ) +
  coord_quickmap() +
  labs(
    title   = "No-kill gap by state, 2025",
    caption = "Source: Best Friends Animal Society (compiled by Moe Kahok), via TidyTuesday 2026-12-08. DC not shown."
  ) +
  theme_void() +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))