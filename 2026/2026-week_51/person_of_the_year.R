library(tidyverse)
library(string2path)
library(camcorder)

gg_record(dir = "tidytuesday-temp", device = "png", width = 10, height = 13.8, units = "in", dpi = 320)

poty <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-15/clean_table.csv')

covers <- poty |>
  mutate(
    kind = case_when(str_starts(gender, "Group") ~ "Group", gender == "Woman" ~ "Woman", .default = "Man"),
    name = if_else(kind == "Group", str_remove(name, "^The "), name),
    n_yr = n(), i = row_number(),
    .by = year
  ) |>
  mutate(
    id = row_number(),
    row = year %/% 10 - 192,
    xmin = year %% 10, xmax = xmin + 0.88,
    ymax = -row * 1.2 + 1.14 - (i - 1) * 1.14 / n_yr,
    ymin = ymax - 1.14 / n_yr
  )

lines <- covers |>
  mutate(
    text = map(str_split(str_to_upper(name), " "), \(words) {
      new_line <- nchar(words) > 2 & !(lag(words, default = "") == "THE" & length(words) > 2)
      new_line[1] <- TRUE
      map_chr(split(words, cumsum(new_line)), str_flatten, collapse = " ")
    }),
    text = case_when(
      name == "Elizabeth II" ~ list(c("ELIZA-", "BETH II")),
      name == "Francis" ~ list(c("FRAN-", "CIS")),
      name == "David Ho" ~ list(c("DAVID", "HO")),
      name == "Architects of AI" ~ list(c("ARCHITECTS", "OF AI")),
      name == "Inheritor" ~ list(c("INHER-", "ITOR")),
      name == "Computer" ~ list(c("COM-", "PUTER")),
      name == "Peacemakers" ~ list(c("PEACE-", "MAKERS")),
      name == "Whistleblowers" ~ list(c("WHISTLE-", "BLOWERS")),
      name == "Protester" ~ list(c("PRO-", "TESTER")),
      name == "Guardians" ~ list(c("GUARD-", "IANS")),
      .default = text
    )
  ) |>
  select(id, xmin, xmax, ymin, ymax, kind, text) |>
  unnest(text)

# glyph outlines of every line, in a 0–1 box
outlines <- lines |>
  distinct(text) |>
  reframe(string2path(text, systemfonts::match_fonts("Impact")$path), .by = text) |>
  mutate(aspect = diff(range(y)) / diff(range(x)), x = scales::rescale(x), y = scales::rescale(y), .by = text)

# each line fills the cover width (minus 0.03 padding); heights stretch to fill the cover, up to 2.6 times, and center vertically
glyphs <- lines |>
  left_join(distinct(outlines, text, aspect), by = join_by(text)) |>
  mutate(
    line = row_number(),
    w = xmax - xmin - 0.06,
    h = ymax - ymin - 0.06 - 0.015 * (n() - 1),
    band = w * aspect * pmin(h / sum(w * aspect), 2.6),
    lmax = ymax - 0.03 - (h - sum(band)) / 2 - cumsum(band) + band - 0.015 * (line - 1),
    lmin = lmax - band,
    .by = id
  ) |>
  select(id, line, text, xmin, w, lmin, lmax, kind) |>
  left_join(select(outlines, -aspect), by = join_by(text), relationship = "many-to-many") |>
  mutate(px = xmin + 0.03 + x * w, py = lmin + y * (lmax - lmin))

f1 <- "Impact"
f2 <- "Parkinsans"

ggplot() +
  geom_blank(data = covers, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax)) +
  geom_polygon(data = glyphs, aes(px, py, group = interaction(id, line, glyph_id), subgroup = path_id, fill = kind)) +
  geom_text(data = distinct(covers, row), aes(-0.2, -row * 1.2 + 0.57, label = 1920 + row * 10), angle = 90, vjust = 0, family = f2, size = 5.5, color = "#F9B4B4") +
  scale_fill_manual(values = c(Man = "#7E0505", Woman = "white", Group = "#F28080")) +
  coord_equal(expand = FALSE, clip = "off") +
  labs(
    title = "{.black 100 YEARS} {.white 8 WOMEN}",
    subtitle = "Every TIME Person of the Year, 1927–2026. Women in white, men in dark red, and groups, ideas or objects in pink.",
    caption = "Source: Wikipedia · Graphic: Georgios Karamanis"
  ) +
  theme_void(base_family = f2) +
  theme(
    legend.position = "none",
    plot.background = element_rect(fill = "#E90606", color = NA),
    plot.title = marquee::element_marquee(family = f1, size = 50, color = "white", hjust = 0.5, margin = margin(-10, 0, 0, 0)),
    plot.subtitle = marquee::element_marquee(width = 0.92, size = 18, color = "#FBD3D3", lineheight = 0.95, hjust = 0.5, margin = margin(0, 0, 24, 0), style = marquee::modify_style(marquee::classic_style(), "base", align = "center")),
    plot.caption = element_text(size = 13, color = "#F7A6A6", hjust = 0.5, margin = margin(20, 0, 0, 0)),
    plot.margin = margin(40, 40, 30, 40)
  )