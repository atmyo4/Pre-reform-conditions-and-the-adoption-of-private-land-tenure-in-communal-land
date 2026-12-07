library(readxl)
library(tidygeocoder)
library(writexl)
library(dplyr)

################################################################################
# Calculate the straight-line (Euclidean) distance, in km, from the municipal
# capital of the State of Mexico to the Zocalo in Mexico City. Longitude is
# rescaled by cos(latitude) before taking the distance, since 1 degree of
# longitude covers fewer km than 1 degree of latitude away from the equator.
# Without this correction, raw-degree Euclidean distance mixes two different 
# physical units.
################################################################################

edomx_coords <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/ITER_EDOMEX_LONGLAT_FINAL.xlsx", sheet =  "Main")
zocalo_coords <- geo("Zocalo, Mexico City, Mexico", method = "osm")

# Transform coordinates of the municipal capital's from degrees minutes and seconds 
# (ddmmss) into decimal degrees

dms_to_dec <- function(x) {
  x <- as.numeric(x)
  d <- x %/% 10000
  m <- (x %/% 100) %% 100
  s <- x %% 100
  d + m/60 + s/3600
}

edomx_coords$latitud <-  dms_to_dec(edomx_coords$latitud)
edomx_coords$longitud <- -dms_to_dec(edomx_coords$longitud)

# Equirectangular-corrected Euclidean distance, in km: rescale the longitude
# difference by cos(mean latitude) so it's on the same km-per-degree footing
# as the latitude difference, then convert degrees to km via Earth's radius
earth_radius_km <- 6371
deg2rad <- function(deg) deg * pi / 180

mean_lat_rad <- deg2rad((edomx_coords$latitud + zocalo_coords$lat) / 2)
dx <- deg2rad(edomx_coords$longitud - zocalo_coords$long) * cos(mean_lat_rad)
dy <- deg2rad(edomx_coords$latitud  - zocalo_coords$lat)

edomx_coords$dist_zocalo_km <- earth_radius_km * sqrt(dx^2 + dy^2)

edomx_coords_final <- edomx_coords %>% 
  select(mun_code, nom_mun_1990, dist_zocalo_km)

write_xlsx(list(Main = edomx_coords_final, Supp = edomx_coords),
           path = "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/EuclideanDistance_FINAL.xlsx")
