# Change in total fertility rate (TFR) by country, 2015-2025
# Data: registered TFR from national statistical offices, compiled by
# @BirthGauge (X), transcribed to birthgauge_tfr.csv. 2024 is used where 2025
# is not yet available (marked *). Draft, local only.

library(tidyverse)
library(sf)
library(rnaturalearth)
library(showtext)

font_add_google("Roboto Condensed", "roboto_condensed")
showtext_auto()
showtext_opts(dpi = 300)

bg_color <- "#F5F0E8"

# ---- 1. Data ---------------------------------------------------------------
tfr <- read_csv("demography/2026_fertmap/birthgauge_tfr.csv", show_col_types = FALSE) |>
  filter(level == "country") |>
  mutate(
    used_2024 = is.na(tfr_2025) & !is.na(tfr_2024),
    tfr_end = coalesce(tfr_2025, tfr_2024)
  ) |>
  filter(!is.na(tfr_end), !is.na(tfr_2015)) |>
  mutate(
    change = round(100 * (tfr_end / tfr_2015 - 1), 1),
    bin = case_when(
      round(change, 1) == 0 ~ "No change",
      change <= -40 ~ "Decline of 40% or more",
      change <= -25 ~ "Decline of 25–<40%",
      change <= -10 ~ "Decline of 10–<25%",
      change <  0   ~ "Decline of less than 10%",
      change >  0   ~ "Growth"
    )
  )

bin_levels <- c("Decline of 40% or more", "Decline of 25\u2013<40%",
                "Decline of 10\u2013<25%", "Decline of less than 10%",
                "No change", "Growth")

# Continuous diverging scale, same stops as the original: -60 .. 0 .. +30
fill_limits <- c(-60, 30)
fill_stops  <- c(-60,       -50,       -40,       -32,       -25,       -18,
                 -12,       -7,        -3,        0,         3,         8,
                 15,        22,        30)
fill_cols   <- c("#0B0614", "#241040", "#3E1A6B", "#5C2A8C", "#7E2A86", "#9A2268",
                 "#B71C4A", "#D92B3A", "#F4806A", "#F7E15A", "#C9E89A", "#6CC072",
                 "#23964F", "#0E6A3A", "#022E1A")
fill_ramp <- scales::gradient_n_pal(fill_cols, scales::rescale(fill_stops, from = fill_limits))

counts <- tfr |> count(bin) |> mutate(bin = factor(bin, bin_levels)) |> arrange(bin) |>
  filter(!is.na(bin))
bin_mid <- c("Decline of 40% or more" = -50, "Decline of 25\u2013<40%" = -32,
             "Decline of 10\u2013<25%" = -17, "Decline of less than 10%" = -5,
             "No change" = 0, "Growth" = 12)

# ---- 2. Geometry -----------------------------------------------------------
world <- ne_countries(scale = 50, returnclass = "sf") |>
  filter(iso_a3_eh != "ATA") |>
  mutate(iso_a3_eh = if_else(admin == "Kosovo", "XKX", iso_a3_eh)) |>
  select(iso3 = iso_a3_eh, geometry) |>
  left_join(tfr, by = join_by(iso3), relationship = "many-to-one") |>
  mutate(
    area_km2 = as.numeric(st_area(geometry)) / 1e6   # true area, before projecting
  ) |>
  st_transform("+proj=robin")

# Labels: inside (white) for large countries, outside with a leader line
# (dark) for small/crowded ones. Anchor on each country's largest polygon so
# Norway doesn't land on Svalbard or France in French Guiana.
inside_extra <- c("ESP", "FRA", "UKR", "SWE", "TUR", "IRN")
outside_iso3 <- c(
  "PRT", "GBR", "IRL", "DEU", "ITA", "POL", "GRC", "ROU", "HUN", "FIN",
  "NOR", "KOR", "JPN", "TWN", "PHL", "VNM", "CHL", "URY", "CUB", "UZB",
  "HKG", "MAC", "SGP", "ISR", "BGD", "MYS", "THA", "LKA"
)
west_eu <- c("PRT", "GBR", "IRL", "DEU", "ITA", "NOR")
east_eu <- c("POL", "ROU", "HUN", "FIN", "BGD")   # pushed right

labels <- world |>
  filter(!is.na(change)) |>
  st_cast("POLYGON", warn = FALSE) |>
  mutate(poly_area = as.numeric(st_area(geometry))) |>
  slice_max(poly_area, n = 1, by = iso3, with_ties = FALSE) |>
  mutate(
    label = paste0(sprintf("%+.1f%%", change) |> str_replace("-", "\u2212"),
                   if_else(used_2024, "*", "")),
    pt = st_point_on_surface(geometry),
    where = case_when(
      iso3 %in% outside_iso3 ~ "outside",
      area_km2 > 1e6 | iso3 %in% inside_extra ~ "inside"
    ),
    size = if_else(area_km2 > 2.5e6, 4.8, 3.7),
    text_col = if_else(between(change, -6, 8), "grey10", "white"),  # dark on light tones
    nudge_x = case_when(iso3 %in% west_eu ~ -1.6e6,
                        iso3 %in% east_eu ~  1.6e6,
                        .default = 0)
  ) |>
  filter(!is.na(where)) |>
  arrange(desc(area_km2)) |>          # bigger countries win overlaps
  st_set_geometry("pt")

# ---- 3. Plot ---------------------------------------------------------------
p <- ggplot(data = world) +
  geom_sf(mapping = aes(fill = change), color = "white", linewidth = 0.1) +
  geom_sf_text(data = filter(labels, where == "inside"),
               mapping = aes(label = label, color = text_col),
               size = filter(labels, where == "inside")$size,
               family = "roboto_condensed", fontface = "plain",
               check_overlap = TRUE) +
  scale_color_identity() +
  ggrepel::geom_text_repel(
    data = filter(labels, where == "outside"),
    mapping = aes(label = label, geometry = pt),
    stat = "sf_coordinates",
    nudge_x = filter(labels, where == "outside")$nudge_x,
    family = "roboto_condensed", fontface = "plain", size = 3.7, color = "grey10",
    bg.color = bg_color, bg.r = 0.12,
    min.segment.length = 0, segment.color = "grey30", segment.size = 0.3,
    box.padding = 0.4, force = 3, max.overlaps = Inf, seed = 1
  ) +
  scale_fill_gradientn(
    colours = fill_cols, values = scales::rescale(fill_stops, from = fill_limits),
    limits = fill_limits, oob = scales::squish, na.value = "grey85",
    breaks = seq(-60, 30, 10),
    labels = \(x) str_replace(sprintf("%+d", as.integer(x)), "-", "\u2212") |>
      str_replace("^\\+0$", "0"),
    name = "Change in TFR compared with 2015, %"
  ) +
  # key with counts per class, over the empty South Pacific
  annotate("text", x = -1.66e7, y = -2.2e6, hjust = 0, size = 4.6,
           family = "roboto_condensed", fontface = "bold",
           label = sprintf("%d countries and territories", sum(counts$n))) +
  annotate("point", x = -1.64e7, y = -2.2e6 - 6.2e5 * seq_len(nrow(counts)),
           shape = 15, size = 6, color = fill_ramp(scales::rescale(bin_mid[as.character(counts$bin)], from = fill_limits))) +
  annotate("text", x = -1.60e7, y = -2.2e6 - 6.2e5 * seq_len(nrow(counts)),
           hjust = 0, size = 4.4, family = "roboto_condensed",
           label = as.character(counts$bin)) +
  annotate("text", x = -1.05e7, y = -2.2e6 - 6.2e5 * seq_len(nrow(counts)),
           hjust = 1, size = 4.4, family = "roboto_condensed", label = counts$n) +
  labs(
    title = "Change in total fertility rates by country, 2015\u20132025",
    subtitle = sprintf("%d countries and territories. TFR in 2025 compared with 2015.",
                       nrow(filter(tfr, !is.na(change)))),
    caption = paste0(
      "Grey: no data for comparison. * 2024 data were used for ",
      str_flatten_comma(sort(tfr$country[tfr$used_2024]), last = " and "), ".\n",
      "José Caro - @caroisallin - Based on @data_stern\n",
      "Source: national statistical offices, compiled by @BirthGauge"
    )
  ) +
  coord_sf(expand = FALSE, datum = NA) +
  theme_void(base_family = "roboto_condensed") +
  theme(
    plot.background  = element_rect(fill = bg_color, color = NA),
    plot.title       = element_text(face = "bold", size = 26, hjust = 0.5),
    plot.subtitle    = element_text(size = 16, color = "grey35", hjust = 0.5,
                                    margin = margin(t = 4, b = 6)),
    plot.caption     = element_text(size = 11, color = "grey50", hjust = 1),
    legend.position  = "bottom",
    legend.title     = element_text(size = 14, hjust = 0.5),
    legend.title.position = "top",
    legend.text      = element_text(size = 12),
    legend.key.width = unit(24 / 5, "cm"),   # colourbar draws 5x key width
    legend.key.height = unit(0.35, "cm"),
    plot.margin      = margin(8, 8, 8, 8)
  ) +
  guides(fill = guide_colourbar(ticks = FALSE))

ggsave("demography/2026_fertmap/fertility_map.png", plot = p,
       width = 14, height = 8.4, units = "in", dpi = 300, bg = bg_color)

# ---- 4. Numbers for the narrative ------------------------------------------
print(counts)
tfr |> filter(!is.na(change)) |> arrange(change) |>
  select(country, tfr_2015, tfr_2025, change) |> print(n = 12)
tfr |> filter(!is.na(change)) |> arrange(desc(change)) |> print(n = 8)
tfr |> filter(country %in% c("Spain", "China", "South Korea", "Argentina", "Chile",
                             "United States", "Nigeria", "Niger", "India", "France",
                             "Kazakhstan", "Uzbekistan", "Brazil", "Mexico")) |>
  select(country, tfr_2015, tfr_2025, change) |> print()
