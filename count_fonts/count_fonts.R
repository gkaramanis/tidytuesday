library(tidyverse)
library(camcorder)

gg_record(here::here("tidytuesday-temp"), width = 13, height = 8, dpi = 320)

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

# Fonts set directly (family = "Font") or through variables (f1 <- "Font")
families <- code |>
  mutate(
    fam_direct = str_match(line, "(?:font)?family = \"([^\"]+)\"")[, 2],
    fam_var = str_match(line, "\\bf\\d[a-z0-9]* (?:=|<-) \"([^\"]+)\"")[, 2],
    fam = coalesce(fam_direct, fam_var)
  ) |>
  filter(!is.na(fam)) |>
  distinct(year, rel_path, fam) |>
  count(year, fam) |>
  mutate(
    freq = round(n / sum(n) * 100, 1),
    total_fams = sum(n),
    .by = year
  )

top_10 <- families |>
  slice_max(freq, n = 10, with_ties = FALSE, by = year) |>
  arrange(year, freq) |>
  mutate(i = factor(row_number()), .by = year)

c1 <- "grey97" # background
c2 <- "grey20"

ggplot(top_10) +
  geom_col(aes(freq, i, fill = word(fam, 1)), width = 0.6) +
  geom_text(aes(freq + 2, i, label = paste0(freq, "%")), size = 5, hjust = 0, family = "Atkinson Hyperlegible", color = c2) +
  geom_text(aes(-3, i, label = fam, family = fam, color = word(fam, 1)), hjust = 1, size = 5.5) +
  scale_x_continuous(breaks = c(0, 20, 40), limits = c(-60, 55)) +
  coord_cartesian(clip = "off") +
  facet_wrap(vars(year), scales = "free_y") +
  theme_minimal(base_family = "Atkinson Hyperlegible") +
  theme(
    legend.position = "none",
    axis.title = element_blank(),
    axis.text = element_blank(),
    panel.grid = element_blank(),
    plot.background = element_rect(fill = c1, color = NA),
    plot.margin = margin(20, 20, 20, 90),
    strip.text = element_text(size = 25)
  )

# Heatmap ----------------------------------------------------------------

n_scripts <- count(scripts, year, name = "n_scripts")

top_fams <- families |>
  slice_max(n, n = 5, with_ties = FALSE, by = year) |>
  distinct(fam)

fams_share <- families |>
  semi_join(top_fams, by = join_by(fam)) |>
  complete(year, fam, fill = list(n = 0)) |>
  left_join(n_scripts, by = join_by(year)) |>
  mutate(
    share = if_else(n > 0, n / n_scripts * 100, NA),
    light_text = share > 0.4 * max(share, na.rm = TRUE)
  )

# Rows ordered by the latest year's share, ties broken by earlier years
fam_order <- fams_share |>
  select(fam, year, n) |>
  pivot_wider(names_from = year, values_from = n) |>
  arrange(across(rev(as.character(sort(unique(fams_share$year)))), desc)) |>
  pull(fam)

fams_heat <- fams_share |>
  mutate(fam = factor(fam, levels = fam_order))

fam_labels <- fams_heat |>
  distinct(fam)

ggplot(fams_heat, aes(year, fam)) +
  geom_tile(aes(fill = share), color = c1, linewidth = 0.8) +
  geom_text(data = filter(fams_heat, n > 0), aes(label = round(share), color = light_text), size = 3.5, family = "Atkinson Hyperlegible") +
  geom_text(data = fam_labels, aes(x = 2018.4, label = fam, family = fam), hjust = 1, size = 4.5, color = c2) +
  scale_x_continuous(breaks = 2019:2026, position = "top", expand = c(0, 0)) +
  scale_y_discrete(limits = rev) +
  scale_fill_gradientn(colors = MetBrewer::met.brewer("Tam"), limits = c(0, NA), na.value = NA) +
  scale_color_manual(values = c("FALSE" = c2, "TRUE" = "white")) +
  coord_cartesian(clip = "off") +
  labs(
    title = "Fonts in my TidyTuesday scripts",
    subtitle = "Share of each year's scripts that use the font (%), top 5 fonts per year"
  ) +
  theme_minimal(base_family = "Atkinson Hyperlegible") +
  theme(
    legend.position = "none",
    axis.title = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = element_text(size = 14, color = c2, family = "OpenMono Kinky"),
    panel.grid = element_blank(),
    plot.background = element_rect(fill = c1, color = NA),
    plot.title = element_text(size = 20, face = "bold", color = c2),
    plot.subtitle = element_text(size = 12, color = c2, margin = margin(4, 0, 12, 0)),
    plot.margin = margin(20, 20, 20, 195)
  )
