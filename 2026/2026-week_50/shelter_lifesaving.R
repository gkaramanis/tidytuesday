library(tidyverse)
library(sf)
library(camcorder)

gg_record(dir = "tidytuesday-temp", device = "png", width = 10, height = 8.2, units = "in", dpi = 320)

shelter_lifesaving <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-08/shelter_lifesaving.csv')

# Move Alaska and Hawaii to insets below the lower 48. popgrid keeps detached
# landmasses where they sit relative to the mainland, so at their real
# positions the map would be mostly empty ocean. Scale matters little: popgrid
# resizes each landmass to its quota; `to` sets where it ends up.
shift_state <- function(geom, scale, to) {
  ctr <- st_coordinates(st_centroid(st_union(geom)))[1, ]
  (geom - ctr) * scale + to
}

states_raw <- rnaturalearth::ne_states(country = "United States of America", returnclass = "sf") |>
  select(state = name) |>
  st_transform(5070) |>
  # Drop islands under 1,000 km², which popgrid would treat as separate landmasses
  st_cast("MULTIPOLYGON") |>
  st_cast("POLYGON", warn = FALSE) |>
  mutate(area = as.numeric(st_area(geometry))) |>
  filter(area > 1e9 | area == max(area), .by = state) |>
  group_by(state) |>
  summarise(.groups = "drop")

ak <- states_raw$state == "Alaska"
hi <- states_raw$state == "Hawaii"
states_raw$geometry[ak] <- shift_state(states_raw$geometry[ak], 0.35, c(-1.7e6, 0.3e6))
states_raw$geometry[hi] <- shift_state(states_raw$geometry[hi], 1, c(-0.6e6, 0.3e6))
st_crs(states_raw) <- 5070

# Upper-bound states ("<50") go to 0 with the no-kill states; popgrid drops zero-cell states
states_gap <- states_raw |>
  left_join(shelter_lifesaving, by = join_by(state), relationship = "one-to-one", unmatched = "error") |>
  mutate(gap_cells = if_else(gap_is_upper_bound, 0, gap))

# One cell = 100 animals
cells <- popgridR::popgrid(states_gap, values = "gap_cells", region_col = "state", value_per_cell = 100, max_pocket = 0.015)

top_states <- shelter_lifesaving |> slice_max(gap, n = 6) |> pull(state)

top_pal <- set_names(c("#1f4e79", "#2a9d8f", "#e9a03b", "#7b5ea7", "#d1495b", "#5c8a3a"), top_states)

cells <- cells |>
  mutate(fill_group = if_else(region_name %in% top_states, region_name, "Other"))

state_outlines <- cells |>
  group_by(region_name) |>
  summarise(.groups = "drop") |> 
  st_buffer(1) |> 
  st_buffer(-1) |> 
  left_join(shelter_lifesaving |> select(region_name = state, gap), by = join_by(region_name)) |>
  mutate(
    abb = coalesce(state.abb[match(region_name, state.name)], if_else(region_name == "District of Columbia", "DC", NA)),
    label = if_else(region_name %in% top_states, paste0(abb, "\n", scales::comma(gap)), abb)
  )

# Label each state at the center of the largest circle that fits in its largest piece
label_pieces <- state_outlines |>
  st_cast("MULTIPOLYGON") |>
  st_cast("POLYGON", warn = FALSE) |>
  slice_max(st_area(geometry), n = 1, by = region_name, with_ties = FALSE)

# st_inscribed_circle() returns the circles followed by as many empty geometries
label_circles <- st_inscribed_circle(st_geometry(label_pieces), dTolerance = 1000) |> head(nrow(label_pieces))

label_pts <- label_pieces |> st_set_geometry(st_centroid(label_circles))

# State names in their fill colors double as the legend
top_gap <- shelter_lifesaving |> filter(state %in% top_states) |> pull(gap) |> sum()
top_share <- top_gap / sum(shelter_lifesaving$gap)
top_spans <- str_glue("{{{top_pal} **{names(top_pal)}**}}")
top_names <- paste0(paste(head(top_spans, -1), collapse = ", "), " and ", tail(top_spans, 1))

subtitle <- str_glue("Best Friends Animal Society counts a shelter as no-kill when it saves at least 90% of its dogs and cats. The **no-kill gap** is how many more animals shelters would have had to save in 2025 to all reach that mark. Six states hold {scales::percent(top_share)} of the national gap, or {scales::comma(top_gap)} animals: {top_names}. Each square is 100 animals.")

f1 <- "Founders Grotesk"

ggplot(cells) +
  geom_sf(aes(fill = fill_group), color = "grey99", linewidth = 0.1) +
  geom_sf(data = state_outlines, fill = NA, color = "white", linewidth = 0.4) +
  ggrepel::geom_text_repel(data = label_pts, aes(label = label, geometry = geometry), size = 5, color = "white", fontface = "bold", stat = "sf_coordinates", bg.color = "grey10", force = 0.3, force_pull = 2, point.size = NA, seed = 909, min.segment.length = Inf) +
  scale_fill_manual(values = c(top_pal, Other = "grey75")) +
  labs(
    title = "Most of the no-kill gap sits in six states",
    subtitle = subtitle,
    caption = "Source: Best Friends Animal Society, compiled by Moe Kahok (Wagopedia) · Graphic: Georgios Karamanis"
  ) +
  theme_void(base_family = f1) +
  theme(
    legend.position = "none",
    plot.background = element_rect(fill = "grey99", color = NA),
    plot.margin = margin(20, 20, 15, 20),
    plot.title = element_text(size = 22, face = "bold", margin = margin(0, 0, 8, 0)),
    plot.subtitle = marquee::element_marquee(size = 14, width = 0.99, lineheight = 1, margin = margin(0, 0, 15, 0)),
    plot.caption = element_text(size = 10, color = "grey20", hjust = 0)
  )

