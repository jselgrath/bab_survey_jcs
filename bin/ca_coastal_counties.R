# Jennifer Selgrath
# California Marine Sanctuary Foundation
# California Ocean Access: Benefits and Barriers (bab)

# Goal : to map coastal zip codes

# ------------------
library(sf)
library(tidyverse)
library(dplyr)
library(units)

# Load data ----------------------------------------------------------------
rm(list = ls(all = TRUE))
setwd("C:/Users/Jennifer.Selgrath/Documents/r_projects/bab_survey_jcs")

# 1 mile in meters (1609.344 m)
dist_1_mile <- units::set_units(1, "mile") |>
  units::set_units("m") |>
  as.numeric()

# 1. Read layers (keep zip_code as character)
zips <- st_read("./gis_data/zip_codes_ca/california_zip_codes4.shp", quiet = TRUE) %>%
  mutate(zip_code = as.character(zip_code)) %>%
  st_make_valid()

cz <- st_read("./gis_data/coastal_zone_polygon/coastal_zone_polygon.shp", quiet = TRUE) %>%
  st_make_valid()

coastline<-st_read("G:/My Drive/research/gis/ca_bounadries_waters/Coastline_CA.shp", quiet = TRUE) %>%
  st_make_valid()

plot(coastline)
  

# buffered coastal shapefile (from Mari/ CINMS 1 mile and included one additional zip on tijuana river in flood plane by estuary)
zip_coastal<-st_read("./gis_data/zip_coastal/zip_coastal_1mile.shp", quiet = TRUE) %>%
  st_make_valid()%>% 
  glimpse()

# 2. Match CRS (use a projected CA CRS like CA Albers EPSG:3310 for spatial operations)
target_crs <- 3310
zips  <- st_transform(zips, target_crs)
cz    <- st_transform(cz, target_crs)
coastline <- st_transform(coastline, target_crs)
zip_coastal <- st_transform(zip_coastal, target_crs)

# or remake
# Keep zip code polygons within 1 mile of the coastline
zips_near_coast <- zips%>%
  sf::st_filter(
    coastline,
    .predicate = sf::st_is_within_distance,
    dist = dist_1_mile
  )



# convert ave file made in GIS to a tibble -----
d1<-zip_coastal%>%
  as_tibble()%>%
  select(zip_code)%>%
  glimpse()


plot(zip_coastal[1])

unique(coast$ATTRIBUTE)

# 3. Filter to ZIP codes in the Coastal Zone that touch/intersect the coast/bay layer
# Note: st_intersects() is generally safer than st_touches() on real-world GIS boundaries
cz_zips <- zips[lengths(st_intersects(zips, cz)) > 0, ]

coastal_zips <- cz_zips[lengths(st_intersects(cz_zips, coast)) > 0, ] %>%
  distinct(zip_code, .keep_all = TRUE)

# 4. Inspect and export
glimpse(coastal_zips)
plot(coastal_zips[1])
st_write(coastal_zips, "./gis_results/zip_coastal_no_sf_bay.shp", delete_layer = TRUE)
write_csv(d1,"./doc/zip_coastal_1mile.csv")

