library(tidyverse)
library(sf)
library(patchwork)
library(camcorder)

gg_record(dir = "tidytuesday-temp", device = "png", width = 9.5, height = 8, units = "in", dpi = 320)

catholic_miracles <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-01/catholic_miracles.csv')

lh <- catholic_miracles |>
  filter(category == "Lourdes Healing") |>
  # fix typo and use English names
  mutate(city = case_when(
    city == "Lons-le-Saulnier" ~ "Lons-le-Saunier",
    city == "Vienne" & country == "Austria" ~ "Vienna",
    city == "Salerne" ~ "Salerno",
    city == "San Remo" ~ "Sanremo",
    .default = city
  ))

lh_geo <- lh |>
  tidygeocoder::geocode(city = city, country = country, method = "osm")

# ETRS-LAEA / EPSG:3035
proj <- "+proj=laea +lat_0=52 +lon_0=10 +x_0=4321000 +y_0=3210000 +ellps=GRS80 +units=m +no_defs"

# year is the year of recognition; the four 1858 cures were recognized in 1862
eras <- c("1862", "1907–13", "1946–76", "1999–2018")
# Tam without its palest yellow, which is unreadable on the light background
pal <- MetBrewer::met.brewer("Tam")[-1]

lh_era <- lh_geo |>
  mutate(
    year = if_else(year == 1858, 1862, year),
    era = cut(year, c(1850, 1900, 1940, 1990, 2030), labels = eras)
  )

lh_towns <- lh_era |>
  distinct(city, country, long, lat) |>
  st_as_sf(coords = c("long", "lat"), crs = 4326, remove = FALSE) |>
  st_transform(crs = proj)

# one square per cure, in a small grid centered on its town, oldest first
gap <- 24000

lh_sf <- lh_era |>
  st_as_sf(coords = c("long", "lat"), crs = 4326) |>
  st_transform(crs = proj) |>
  mutate(x = st_coordinates(geometry)[, 1], y = st_coordinates(geometry)[, 2]) |>
  st_drop_geometry() |>
  arrange(year) |>
  mutate(
    n = n(),
    i = row_number() - 1,
    cols = ceiling(sqrt(n)),
    rows = ceiling(n / cols),
    x = x + (i %% cols - (cols - 1) / 2) * gap,
    y = y - (i %/% cols - (rows - 1) / 2) * gap,
    .by = c(city, country)
  ) |>
  st_as_sf(coords = c("x", "y"), crs = proj)

# frame around each town with more than one cure
pad <- gap * 0.7

town_frames <- lh_sf |>
  filter(n > 1) |>
  group_by(city, country) |>
  summarise(geometry = st_union(geometry), .groups = "drop") |>
  mutate(geometry = map(geometry, \(g) {
    bb <- st_bbox(g) + c(-pad, -pad, pad, pad)
    st_as_sfc(bb)[[1]]
  }) |> st_sfc(crs = proj))

lourdes <- lh_towns |>
  filter(city == "Lourdes")

multi_towns <- lh_era |>
  count(city, country) |>
  filter(n > 1)

lh_labels <- lh_towns |>
  filter(country != "France" | city %in% multi_towns$city)

eu <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf") |>
  filter(continent %in% c("Europe", "Africa", "Asia")) |>
  st_transform(crs = proj)

f1 <- "Graphik"
f2 <- "IBM Plex Mono"
ink <- "#35322E"
sea <- "#E3EBF1"

map <- ggplot() +
  geom_sf(data = eu, fill = "#F7F6F3", color = "#CFCBC5", linewidth = 0.2) +
  geom_sf(data = filter(eu, admin == "France"), fill = "white", color = "#A8A39B", linewidth = 0.35) +
  geom_sf(data = lh_sf, aes(color = year), shape = 15, size = 2) +
  geom_sf(data = town_frames, fill = NA, color = "#68635C", linewidth = 0.3) +
  geom_sf(data = lourdes, shape = 21, size = 10, stroke = 0.8, fill = NA, color = ink) +
  geom_sf_text(data = lourdes, label = "Lourdes", family = f1, fontface = "bold", size = 3.5, color = ink, nudge_y = -0.6) +
  ggrepel::geom_text_repel(data = lh_labels, aes(label = city, geometry = geometry), stat = "sf_coordinates", family = f1, size = 3.5, color = ink, seed = 49, point.size = 3, box.padding = 0.4, min.segment.length = 0.5, segment.size = 0.2) +
  scale_color_gradientn(colors = pal, limits = c(1862, 2018)) +
  coord_sf(crs = proj, default_crs = 4326, xlim = c(-5, 18), ylim = c(35, 52), expand = FALSE) +
  theme_void(base_family = f1) +
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = sea, color = NA)
  )

timeline_dots <- lh_era |>
  arrange(year) |>
  mutate(stack = row_number(), .by = year)

era_labels <- timeline_dots |>
  summarise(year = mean(range(year)), stack = max(stack), .by = era)

timeline <- ggplot(timeline_dots, aes(stack, year, color = year)) +
  geom_tile(aes(fill = year), linewidth = 0.2, color = "#FCFBFA") +
  geom_text(data = era_labels, aes(label = era, color = year), family = f2, size = 3, hjust = 0, nudge_x = 3, fontface = "bold") +
  scale_y_reverse(breaks = seq(1860, 2020, 20)) +
  scale_x_continuous(limits = c(0, 22)) +
  coord_fixed(clip = "off") +
  scale_color_gradientn(colors = pal, limits = c(1862, 2018)) +
  scale_fill_gradientn(colors = pal, limits = c(1862, 2018)) +
  theme_minimal(base_family = f2) +
  theme(
    legend.position = "none",
    plot.background = element_rect(fill = "#FCFBFA", color = NA),
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = 9, color = ink),
    axis.ticks.y = element_line(color = "#9C978F", linewidth = 0.3),
    axis.line.y = element_line(color = "#9C978F", linewidth = 0.3)
  )

(timeline | map) +
  plot_layout(widths = c(1, 4)) +
  plot_annotation(
    title = "Miracles come in waves",
    subtitle = str_wrap("The Church has recognized Lourdes cures in four distinct periods, most of them in the years around 1908 and in the decades after World War II. Each square is one cure, shown at the healed person’s hometown.", 120),
    caption = "Source: Lourdes Sanctuary · Graphic: Georgios Karamanis",
    theme = theme(
      plot.background = element_rect(fill = "#FCFBFA", color = NA),
      plot.title = element_text(family = f1, face = "bold", size = 20, color = ink, margin = margin(0, 0, 6, 0)),
      plot.subtitle = element_text(family = f1, size = 11.5, color = ink, lineheight = 1.2, margin = margin(0, 0, 12, 0)),
      plot.caption = element_text(family = f1, size = 10, color = "#68635C", hjust = 0),
      plot.margin = margin(15, 15, 10, 15)
    )
  )
