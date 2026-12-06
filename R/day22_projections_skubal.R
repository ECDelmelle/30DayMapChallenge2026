# Day 22 — Projections --------------------------------------------------------
# Welcome to Queens, Tarik Skubal.
#
# On Nov 22, 2026 Skubal agreed to a 9-year, $450M deal with the Mets, the
# richest contract ever for a pitcher. His road: Detroit -> Los Angeles (half a
# season with the Dodgers) -> Queens.
#
# Projection: azimuthal equidistant centred on Citi Field. It is true to scale
# only along lines that run out from the centre, so:
#   * every ring is a true distance from Citi Field (Comerica and Dodger Stadium
#     each sit on their own ring), and
#   * every great circle through Queens is a straight line. Detroit -> Queens and
#     LA -> Queens are straight; Detroit -> LA, which doesn't pass the centre,
#     bends.
# The inset is the same projection for the whole planet: the world as seen from
# Queens. Its outer edge is a single point, NYC's antipode in the Indian Ocean
# southwest of Australia, stretched into a circle.
#
# Data: Natural Earth (rnaturalearth), ballpark coordinates by hand.

library(tidyverse)
library(sf)
library(rnaturalearth)     # also needs rnaturalearthdata for scale = 50
library(patchwork)
library(ggtext)
source("R/theme_ed.R")
sf_use_s2(TRUE)

# ---- Mets palette (overrides magenta for today) -------------------------------
mets <- list(
  blue    = "#002D72",
  blue_lt = "#5D7FB3",
  orange  = "#FF5910",
  or_lt   = "#FFB48F",
  ring    = "#C9D3E3"
)

# ---- Mets-ish type -------------------------------------------------------------
# Graduate: a free collegiate block face, close to the Mets' uniform lettering
# and numbers. Oswald: a condensed sans for everything else, scoreboard-style.
# Both come from Google Fonts via systemfonts; falls back to your usual font.
get_font <- function(family) {
  have <- function() family %in% systemfonts::system_fonts()$family ||
    family %in% systemfonts::registry_fonts()$family
  if (!have()) try(systemfonts::require_font(family), silent = TRUE)
  if (have()) family else { message(family, " not found, using ", ed_font); ed_font }
}
mets_display <- get_font("Graduate")
mets_text    <- get_font("Oswald")

# ---- Centre + ballparks ------------------------------------------------------
citi <- c(lon = -73.8458, lat = 40.7571)
crs_citi <- sprintf("+proj=aeqd +lat_0=%f +lon_0=%f +datum=WGS84 +units=m",
                    citi["lat"], citi["lon"])
mi <- 1609.344
r_max_mi <- 3000                 # radius of the main map

parks <- tribble(
  ~park,             ~team,                ~lat,     ~lon,
  "Citi Field",      "New York Mets",      40.7571,  -73.8458,
  "Comerica Park",   "Detroit Tigers",     42.3390,  -83.0485,
  "Dodger Stadium",  "Los Angeles Dodgers", 34.0739, -118.2400
) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)

parks$dist_mi <- as.numeric(st_distance(parks, parks[1, ])) / mi
parks_p <- st_transform(parks, crs_citi)
print(st_drop_geometry(parks)[, c("park", "dist_mi")])

# ---- Base layers, clipped to a disk around Citi Field ------------------------
# Clip on the sphere first (s2 geodesic buffer), then project, so nothing
# wraps strangely. Tiny negative buffer avoids sliver artefacts at the edge.
world <- ne_countries(scale = 50, returnclass = "sf") |> st_make_valid()
# States/provinces: 1:50m Natural Earth admin-1, read straight from the Natural
# Earth GitHub repo (ne_states() would need rnaturalearthhires, which isn't on
# CRAN). Cached in Data/ after the first run.
admin1_file <- "Data/ne_50m_admin_1_states_provinces_lakes.geojson"
dir.create("Data", showWarnings = FALSE)
if (!file.exists(admin1_file))
  download.file(paste0("https://raw.githubusercontent.com/nvkelso/natural-earth-vector/",
                       "master/geojson/ne_50m_admin_1_states_provinces_lakes.geojson"),
                admin1_file, mode = "wb")
states <- st_read(admin1_file, quiet = TRUE) |>
  filter(admin %in% c("United States of America", "Canada", "Mexico")) |>
  st_make_valid()

disk_ll <- st_buffer(st_sfc(st_point(citi), crs = 4326), (r_max_mi + 150) * mi)
clip_proj <- function(x, disk) {
  x |> st_intersection(disk) |> st_transform(crs_citi) |>
    st_make_valid() |> st_collection_extract("POLYGON")
}
land   <- world  |> select(name) |> clip_proj(disk_ll)
admin1 <- states |> select(name) |> clip_proj(disk_ll)

disk <- st_buffer(st_sfc(st_point(c(0, 0)), crs = crs_citi), r_max_mi * mi,
                  nQuadSegs = 180)
land   <- st_intersection(land, disk)
admin1 <- st_intersection(admin1, disk)

# ---- Distance rings ------------------------------------------------------------
# In this projection a circle around the centre is a true distance ring.
ring_mi <- seq(500, r_max_mi, by = 500)
rings <- tibble(mi = ring_mi) |>
  mutate(geometry = map(mi, \(d) st_boundary(
    st_buffer(st_point(c(0, 0)), d * 1609.344, nQuadSegs = 180)))) |>
  st_as_sf(crs = crs_citi)

# Ring labels along a bearing out over the Atlantic (south-southeast)
lab_bearing <- 165 * pi / 180     # clockwise from north
ring_labs <- tibble(mi = ring_mi) |>
  mutate(x = sin(lab_bearing) * mi * 1609.344,
         y = cos(lab_bearing) * mi * 1609.344,
         label = paste0(scales::comma(mi), " mi"))

# ---- Label -------------------------------------------------------------------------
pxy <- st_coordinates(parks_p)

# ---- Main map -----------------------------------------------------------------------
lim <- r_max_mi * mi * 1.02
p_main <- ggplot() +
  geom_sf(data = disk, fill = ed$water, colour = NA) +
  geom_sf(data = land, fill = ed$land_nbr, colour = ed$line_nbr, linewidth = 0.2) +
  geom_sf(data = filter(admin1), fill = ed$land, colour = ed$line, linewidth = 0.15) +
  geom_sf(data = rings, colour = "white", linewidth = 0.35, alpha = 0.8) +
  geom_sf(data = disk, fill = NA, colour = mets$blue, linewidth = 0.8) +
  geom_sf(data = parks_p[1, ], shape = 21, size = 6.5, fill = mets$orange,
          colour = mets$blue, stroke = 1.6) +
  geom_text(data = ring_labs, aes(x, y, label = label), family = mets_text,
            size = 2.5, colour = mets$blue_lt, hjust = -0.1) +
  annotate("text", x = pxy[1, 1] + 190e3, y = pxy[1, 2] - 10e3, label = "CITI FIELD",
           hjust = 0, vjust = 0.5, family = mets_display,
           size = 4.2, colour = mets$blue) +
  coord_sf(crs = crs_citi, datum = NA, xlim = c(-lim, lim), ylim = c(-lim, lim),
           expand = FALSE) +
  theme_ed()

# ---- Inset: the whole world from Queens ------------------------------------------
R_earth <- 6371008.8
edge_m  <- pi * R_earth                       # distance to the antipode
# Cut a small cap around the antipode (it's open ocean) so nothing has to be
# stretched around the rim, then project.
antipode <- c(citi["lon"] + 180, -citi["lat"])
cap <- st_buffer(st_sfc(st_point(antipode), crs = 4326), 600e3)
world_p <- world |> select(name) |> st_difference(cap) |>
  st_transform(crs_citi) |> st_make_valid()
world_p <- world_p[!st_is_empty(world_p), ]
globe <- st_buffer(st_sfc(st_point(c(0, 0)), crs = crs_citi), edge_m, nQuadSegs = 180)
zoom  <- st_boundary(disk)

p_inset <- ggplot() +
  geom_sf(data = globe, fill = ed$water, colour = mets$blue, linewidth = 0.5) +
  geom_sf(data = world_p, fill = ed$land, colour = ed$line, linewidth = 0.1) +
  geom_sf(data = zoom, colour = mets$orange, linewidth = 0.5) +
  geom_sf(data = parks_p[1, ], shape = 21, size = 1.6, fill = mets$orange,
          colour = mets$blue, stroke = 0.6) +
  coord_sf(crs = crs_citi, datum = NA, expand = FALSE) +
  labs(caption = "The whole planet, seen from Queens.\nThe outer edge is one point: the antipode,\nin the Indian Ocean off Australia.") +
  theme_void(base_family = mets_text) +
  theme(plot.caption = element_text(size = 7, colour = ed$muted, hjust = 0.5,
                                    lineheight = 1.2, margin = margin(t = 3)))

# ---- Assemble ---------------------------------------------------------------------
title_txt <- paste0(
  "<span style='color:#002D72'>WELCOME TO QUEENS,</span> <span style='color:#FF5910'>TARIK SKUBAL</span>",
  "<br><span style='font-size:18pt; color:#002D72'>9 YEARS · $450 MILLION</span>"
)
sub_txt <- paste0(
  "An azimuthal equidistant projection centred on Citi Field. Distances are true from ",
  "the centre,<br>so every ring is a true distance and every great circle through Queens ",
  "is a straight line."
)

final <- p_main +
  inset_element(p_inset, left = 0.70, bottom = 0.00, right = 1.00, top = 0.34,
                align_to = "panel") +
  plot_annotation(
    title = title_txt, subtitle = sub_txt,
    caption = ed_caption(22, "Projections",
      "Natural Earth. Contract reported Nov 22, 2026 (ESPN, New York Post). Distances are great-circle miles.\n+proj=aeqd +lat_0=40.7571 +lon_0=-73.8458"),
    theme = theme_ed(base_family = mets_text) + theme(
      plot.title = element_markdown(family = mets_display, face = "plain",
                                    size = 27, lineheight = 1.2),
      plot.subtitle = element_markdown(size = 11.5, lineheight = 1.4),
      plot.caption = element_text(size = 8, colour = ed$muted, hjust = 0,
                                  lineheight = 1.3)
    )
  )


final
ed_save(final, 22, "projections_skubal", width = 9.5, height = 10.5)
