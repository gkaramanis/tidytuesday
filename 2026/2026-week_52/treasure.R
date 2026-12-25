library(tidyverse)
library(sf)
library(marquee)
library(camcorder)

gg_record(dir = "tidytuesday-temp", device = "png", width = 11.5, height = 8.5, units = "in", dpi = 320)

treasure <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-22/treasure.csv')

# Name fixes. The last three fold small DCMS areas into a neighbor
fixes <- c(
  "Merseyside" = "Cheshire", "Bristol" = "Gloucestershire", "Rutland" = "Leicestershire",
  "East Riding of Yorkshire" = "East Yorkshire",
  "Lincolnshire, North and North East" = "Lincolnshire", "Teesside, Redcar & Cleveland" = "Durham", "West Midlands" = "Warwickshire"
)

# Shared key: "Yorkshire, North" to "North Yorkshire", "Wiltshire and Swindon" to "Wiltshire"
area_key <- function(x) {
  coalesce(unname(fixes[x]), x) |>
    str_replace("&", "and") |>
    str_replace("(.+), (Greater|North|South|East|West)$", "\\2 \\1") |>
    str_remove(" and .*") |>
    str_remove_all("^The |,")
}

# The pre-2012 table uses other area names
finds <- treasure |>
  filter(Year >= 2012, Area != "Unknown") |>
  mutate(key = area_key(Area)) |>
  summarise(n = sum(n), .by = c(Country, key))

# Ceremonial counties (England, Northern Ireland) and Welsh authorities, pinned to a commit
counties <- read_sf("https://raw.githubusercontent.com/asweigart/no-borders-geography-quiz/f3cad4f2a9688c180bf3655c4f2dd29d7fb0bedc/uk-ceremonial-counties.geojson") |>
  # Drop the Republic of Ireland
  filter(!is.na(county)) |>
  transmute(Country = if_else(county %in% c("Antrim", "Armagh", "Down", "Fermanagh", "Londonderry", "Tyrone"), "Northern Ireland", "England"), key = area_key(county))

wales <- read_sf("https://raw.githubusercontent.com/martinjc/UK-GeoJSON/88339000fc8711feb9c146d5cd7d145bf286350d/json/administrative/wal/lad.json") |>
  transmute(Country = "Wales", key = area_key(LAD13NM))

polygons <- bind_rows(counties, wales) |> st_transform(27700) |> st_make_valid()

# Scottish and Welsh counties match no area and drop out
areas <- polygons |>
  inner_join(finds, by = join_by(Country, key)) |>
  summarise(n = first(n), geometry = st_union(geometry), .by = c(Country, key))

# Every find has a polygon
stopifnot(sum(areas$n) == sum(finds$n))

areas_n <- areas |> filter(n > 0)

land <- st_union(areas)

# 10 km squares over all land in the frame
frame <- st_bbox(c(xmin = -15e4, ymin = floor(st_bbox(land)[["ymin"]] / 1e4) * 1e4, xmax = 74e4, ymax = ceiling(st_bbox(land)[["ymax"]] / 1e4) * 1e4), crs = 27700)

neighbors <- rnaturalearth::ne_countries(scale = 10, returnclass = "sf") |>
  st_make_valid() |>
  st_crop(c(xmin = -12, ymin = 49, xmax = 4, ymax = 57)) |>
  st_transform(27700)

all_land <- st_union(c(st_geometry(polygons), st_geometry(neighbors)))

grid <- st_make_grid(st_as_sfc(frame), cellsize = 1e4) |> st_as_sf() |> st_filter(all_land)

# Farthest-point start, so dots don't clump
spread <- function(cloud, n) {
  picked <- integer(n)
  picked[1] <- sample(nrow(cloud), 1)
  gap <- rep(Inf, nrow(cloud))
  for (i in seq_len(n)) {
    if (i > 1) picked[i] <- which.max(gap)
    gap <- pmin(gap, (cloud[, 1] - cloud[picked[i], 1])^2 + (cloud[, 2] - cloud[picked[i], 2])^2)
  }
  cloud[picked, , drop = FALSE]
}

# k-means on a dense cloud gives even spacing and an exact count
stipple <- function(polygon, n, per_dot = 30, iter = 10) {
  cloud <- st_coordinates(st_sample(polygon, max(n * per_dot, 2000)))
  centers <- suppressWarnings(kmeans(cloud, centers = spread(cloud, n), iter.max = iter, algorithm = "Lloyd"))$centers
  tibble(x = centers[, 1], y = centers[, 2])
}

# About 20 seconds
set.seed(2026)

dots <- map2(areas_n$geometry, areas_n$n, stipple) |> list_rbind()

labels <- tribble(
  ~label, ~x, ~y, ~hjust,
  "Norfolk  \n{#1E1C4B 1,565}", 670000, 318000, 0,
  "Suffolk  \n{#1E1C4B 1,031}", 668000, 262000, 0,
  "Essex  \n{#1E1C4B 1,016}", 660000, 206000, 0,
  "Hampshire  \n{#1E1C4B 1,047}", 398000, 48000, 0.5,
  "Isle of Wight  \n{#1E1C4B 277}", 470000, 50000, 0
)

f1 <- "Space Grotesk"
f2 <- "Graphik"

ggplot() +
  geom_sf(data = grid, fill = NA, color = alpha("#1E1C4B", 0.2), linewidth = 0.12) +
  geom_sf(data = land, fill = "#E1E0D8", color = NA) +
  geom_point(data = dots, aes(x, y), size = 0.5, stroke = 0, color = "#1E1C4B") +
  geom_marquee(data = labels, aes(x, y, label = label, hjust = hjust), family = f2, size = 4, color = "#C95C25", lineheight = 0.95) +
  annotate("segment", x = 404000, y = 68000, xend = 428000, yend = 112000, linewidth = 0.25, color = "#C95C25") +
  annotate("marquee", x = -120000, y = 400000, label = "**Norfolk finds the most {#1E1C4B treasure}**", family = f1, size = 11, color = "#C95C25", hjust = 0, vjust = 1, lineheight = 0.78, width = unit(3, "in")) +
  annotate("marquee", x = -120000, y = 270000, label = "Each dot is one of the 16,936 treasure finds reported in England, Wales and Northern Ireland from 2012 to 2025.  \nDots are spread evenly within the area that reported the find and do not mark find spots. Four counties reported more than 1,000 each. The Isle of Wight is the densest, with 277 finds on 382 km².", width = unit(2.4, "in"), family = f2, size = 4, color = "#1E1C4B", hjust = 0, vjust = 1, lineheight = 1) +
  coord_sf(xlim = c(-150000, 740000), datum = NA, clip = "off", expand = FALSE) +
  labs(caption = "Source: Department for Culture, Media and Sport · Graphic: Georgios Karamanis") +
  theme_void(base_family = f2) +
  theme(
    plot.background = element_rect(fill = "#D5D1C6", color = NA),
    plot.caption = element_text(size = 9, color = "#1E1C4B", hjust = 0, margin = margin(10, 0, 0, 0)),
    plot.margin = margin(20, 20, 15, 20)
  )

