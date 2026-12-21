library(tidyverse)
library(camcorder)

gg_record(here::here("tidytuesday-temp"), width = 12, height = 8, dpi = 320)

# Weekly scripts only, without abandoned versions and Shiny deploy folders
scripts <- tibble(path = fs::dir_ls(here::here(), regexp = "/20\\d{2}/.*\\.R$", recurse = TRUE, type = "file")) |>
  mutate(
    rel_path = str_remove(path, str_c(here::here(), "/")),
    year = as.integer(str_extract(rel_path, "^\\d{4}"))
  ) |>
  filter(!str_detect(rel_path, "deprecated|/old/|rsconnect"))

code <- scripts |>
  mutate(line = map(path, read_lines)) |>
  unnest(line) |>
  mutate(line = str_remove(line, "#.*$"))

# n = number of scripts that use each geom
geoms <- code |>
  mutate(geom = str_extract_all(line, "geom_\\w+")) |>
  unnest(geom) |>
  distinct(year, rel_path, geom) |>
  count(year, geom)

n_scripts <- count(scripts, year, name = "n_scripts")

top_geoms <- geoms |>
  slice_max(n, n = 5, with_ties = FALSE, by = year) |>
  distinct(geom)

geoms_share <- geoms |>
  semi_join(top_geoms, by = join_by(geom)) |>
  complete(year, geom, fill = list(n = 0)) |>
  left_join(n_scripts, by = join_by(year)) |>
  mutate(
    share = if_else(n > 0, n / n_scripts * 100, NA),
    light_text = share > 0.4 * max(share, na.rm = TRUE)
  )

# Rows ordered by the latest year's share, ties broken by earlier years
geom_order <- geoms_share |>
  select(geom, year, n) |>
  pivot_wider(names_from = year, values_from = n) |>
  arrange(across(rev(as.character(sort(unique(geoms_share$year)))), desc)) |>
  pull(geom)

geoms_heat <- geoms_share |>
  mutate(geom = factor(geom, levels = geom_order))

c1 <- "grey97" # background
c2 <- "grey20"

f1 <- "Outfit"

ggplot(geoms_heat, aes(year, geom)) +
  geom_tile(aes(fill = share), color = c1, linewidth = 0.8) +
  geom_text(data = filter(geoms_heat, n > 0), aes(label = round(share), color = light_text), size = 3.5, family = f1) +
  scale_x_continuous(breaks = 2019:2026, position = "top", expand = c(0, 0)) +
  scale_y_discrete(limits = rev, labels = \(x) str_replace(x, "^geom_", "**{#B3B3B3 geom_}") |> str_c("**")) +
  scale_fill_gradientn(colors = MetBrewer::met.brewer("Tam"), limits = c(0, NA), na.value = NA) +
  scale_color_manual(values = c("FALSE" = c2, "TRUE" = "white")) +
  labs(
    title = "Geoms in my TidyTuesday scripts",
    subtitle = "Share of each year's scripts that use the geom (%), top 5 geoms per year"
  ) +
  theme_minimal(base_family = f1) +
  theme(
    legend.position = "none",
    axis.title = element_blank(),
    axis.text.y.left = marquee::element_marquee(size = 12, color = c2, family = f1, hjust = 1, margin = margin(r = 6)),
    axis.text.x = element_text(size = 14, color = c2, family = "OpenMono Kinky"),
    panel.grid = element_blank(),
    plot.background = element_rect(fill = c1, color = NA),
    plot.title = element_text(size = 20, face = "bold", color = c2),
    plot.subtitle = element_text(size = 12, color = c2, margin = margin(4, 0, 12, 0)),
    plot.margin = margin(20, 20, 20, 20)
  )
