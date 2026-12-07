library(readxl)
library(tidygeocoder)
library(httr)
library(jsonlite)
library(dplyr)
library(writexl)

################################################################################
# Calculate driving time/distance from each municipal capital of the State of
# Mexico to the Zocalo in Mexico City. Toluca was tried as a second reference
# city (taking whichever of CDMX/Toluca was closer) but dropped - Toluca
# proximity doesn't capture urbanization pressure the way CDMX proximity
# does, so this reverts to a single destination: the Zocalo only.
#
# Routing uses the public OSRM demo server (http://router.project-osrm.org),
# built on OpenStreetMap road data - this is today's road network, not the
# 1990 one: no API or dataset reconstructs Mexico's historical road network
# for routing, so this is the closest available substitute. It needs no
# account or API key, unlike Google's Distance Matrix/Routes API.
#
# Being a shared public demo server (rate-limited, not for production use),
# requests are spaced out with a short delay and retried once on failure.
################################################################################

edomx_coords <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/ITER_EDOMEX_LONGLAT_FINAL.xlsx", sheet = "Main")
cdmx_coords <- geo("Zocalo, Mexico City, Mexico", method = "osm")

# Transform coordinates of the municipal capitals from degrees minutes and
# seconds (ddmmss) into decimal degrees
dms_to_dec <- function(x) {
  x <- as.numeric(x)
  d <- x %/% 10000
  m <- (x %/% 100) %% 100
  s <- x %% 100
  d + m/60 + s/3600
}

edomx_coords$latitud <- dms_to_dec(edomx_coords$latitud)
edomx_coords$longitud <- -dms_to_dec(edomx_coords$longitud)

# One OSRM driving-route request, with one retry on failure
get_driving_route <- function(lon, lat, dest_lon, dest_lat) {
  url <- sprintf(
    "http://router.project-osrm.org/route/v1/driving/%f,%f;%f,%f?overview=false",
    lon, lat, dest_lon, dest_lat
  )
  for (attempt in 1:2) {
    res <- tryCatch(httr::GET(url, httr::timeout(20)), error = function(e) NULL)
    if (!is.null(res) && httr::status_code(res) == 200) {
      parsed <- jsonlite::fromJSON(httr::content(res, as = "text", encoding = "UTF-8"))
      if (identical(parsed$code, "Ok")) {
        return(data.frame(driving_time_min = parsed$routes$duration[1] / 60,
                           driving_dist_km = parsed$routes$distance[1] / 1000))
      }
    }
    Sys.sleep(2)
  }
  data.frame(driving_time_min = NA_real_, driving_dist_km = NA_real_)
}

cat("Routing to Mexico City...\n")
routes_cdmx <- lapply(seq_len(nrow(edomx_coords)), function(i) {
  r <- get_driving_route(edomx_coords$longitud[i], edomx_coords$latitud[i],
                          cdmx_coords$long, cdmx_coords$lat)
  Sys.sleep(1)  # be polite to the shared public demo server
  r
})
routes_cdmx <- bind_rows(routes_cdmx)

edomx_coords <- bind_cols(edomx_coords, routes_cdmx)
cat("No route to Mexico City:", sum(is.na(edomx_coords$driving_dist_km)), "of", nrow(edomx_coords), "\n")

edomx_coords_final <- edomx_coords %>%
  select(mun_code, nom_mun_1990, driving_dist_km, driving_time_min)

write_xlsx(list(Main = edomx_coords_final, Supp = edomx_coords),
           path = "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/DrivingDist_FINAL.xlsx")
cat("Saved DrivingDist_FINAL.xlsx\n")
