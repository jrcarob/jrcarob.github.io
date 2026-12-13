# Map of research stays and in-person talks/conferences.
# Run from the project root: Rscript talks/map/map_talks.R
# Output: talks/map/map.png
# Talk cities come from talks/talks_*.yml (online talks excluded); update `places` when a new talk is added.

library(sf)
library(ggplot2)
library(ggrepel)
library(giscoR)

blue  <- "#4A7BD6"
brown <- "#A8532B"

places <- read.csv(text = "
city,type,n,lon,lat
Rostock,Stay,3,12.10,54.09
Brussels,Stay,1,4.35,50.85
Munich,Stay,1,11.58,48.14
Barcelona,Stay,1,2.17,41.39
Córdoba,Talk,5,-4.78,37.89
Valencia,Talk,2,-0.38,39.47
Toledo,Talk,2,-4.03,39.86
Palma,Talk,2,2.65,39.57
Alcalá de Henares,Talk,1,-3.36,40.48
Málaga,Talk,1,-4.42,36.72
Manchester,Talk,1,-2.24,53.48
Harrogate,Talk,1,-1.54,53.99
", encoding = "UTF-8")

places$label <- ifelse(places$type == "Talk", paste(places$city, places$n), places$city)
# stays: n only sets dot size; Rostock (n = 3) is drawn bigger because it was a 5-month stay
places$type  <- factor(places$type, c("Stay", "Talk"),
                       c("Research stay", "Talk / conference (in person)"))

pts <- st_transform(st_as_sf(places, coords = c("lon", "lat"), crs = 4326), 3035)
xy  <- st_coordinates(pts)
pts$x <- xy[, 1]
pts$y <- xy[, 2]

world <- gisco_get_countries(resolution = "10", epsg = "3035")
# countries with a stay or talk; update when a city in a new country is added to `places`
visited <- c("ESP", "GBR", "DEU", "BEL")
world$visited <- world$ISO3_CODE %in% visited
box   <- st_bbox(st_transform(st_as_sfc(st_bbox(
  c(xmin = -11, xmax = 17, ymin = 35, ymax = 57), crs = 4326)), 3035))

p <- ggplot() +
  geom_sf(data = world, fill = "#E6E6E6", colour = "white", linewidth = 0.3) +
  geom_sf(data = world[world$visited, ], fill = "#D5EBD0", colour = "white", linewidth = 0.3) +
  geom_point(data = pts, aes(x, y, fill = type, size = n),
             shape = 21, colour = "white", stroke = 0.6, alpha = 0.95) +
  geom_text_repel(data = pts, aes(x, y, label = label), size = 5,
                  colour = "grey20", box.padding = 0.5, min.segment.length = 0,
                  segment.colour = "grey45", segment.size = 0.3, seed = 1) +
  scale_fill_manual(values = c(blue, brown), name = NULL) +
  scale_size_area(max_size = 9, breaks = c(1, 2, 4), name = "Talks per city") +
  guides(
    fill = guide_legend(override.aes = list(size = 5), order = 1),
    size = guide_legend(override.aes = list(fill = brown), order = 2)
  ) +
  coord_sf(xlim = box[c("xmin", "xmax")], ylim = box[c("ymin", "ymax")],
           crs = 3035, expand = FALSE) +
  labs(title = "Stays and presentations, 2019-2027",
       subtitle = sprintf("%d research stays and %d in-person talks in %d cities",
                          sum(places$type == "Research stay"),
                          sum(places$n[places$type != "Research stay"]),
                          sum(places$type != "Research stay")),
       caption = "Sources: carobarrera.com/talks; online talks excluded. Base map: Eurostat GISCO. Projection: ETRS89-LAEA.") +
  theme_void(base_size = 16) +
  theme(plot.title = element_text(face = "bold", size = 19),
        plot.subtitle = element_text(colour = "grey30", margin = margin(4, 0, 8, 0)),
        plot.caption = element_text(colour = "grey45", size = 10, hjust = 0),
        # legend sits on empty Atlantic space instead of a side margin
        legend.position = "inside",
        legend.position.inside = c(0.01, 0.5),
        legend.justification = c(0, 0.5),
        legend.background = element_rect(fill = "white", colour = NA),
        legend.margin = margin(6, 8, 6, 8),
        plot.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(12, 12, 12, 12))

# PNG, not PDF: the figure is for the web page
ggsave(
  "talks/map/map.png", p,
  width = 25, height = 25, units = "cm", dpi = 200, bg = "white"
)
