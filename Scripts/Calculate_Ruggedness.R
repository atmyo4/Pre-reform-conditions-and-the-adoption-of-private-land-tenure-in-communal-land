library(sf)
library(terra)
library(elevatr)
library(exactextractr)
library(dplyr)
library(writexl)

# ---------------------------------------------------------------
# Municipality-level terrain ruggedness (Riley et al. 1999 TRI,
# the standard measure in this literature - cf. Nunn & Puga 2012):
#   1. Download a DEM covering Estado de Mexico (elevatr, AWS tiles).
#   2. Compute TRI per pixel (terra::terrain).
#   3. Average TRI within each municipio polygon, area-weighted
#      (exactextractr, so pixels straddling a boundary are split
#      correctly instead of assigned whole to one side).
# Uses the 1990-boundary polygons (121 municipios: INEGI's 1995
# municipal boundaries, mgm1995, with Valle de Chalco Solidaridad
# (122) dissolved back into Chalco (25) - see
# Merge_MuniBoundaries_1990.R) so this lines up with every other
# source in MasterDataset.xlsx.
# ---------------------------------------------------------------

base_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets"
munis <- st_read(file.path(base_dir, "MuniBoundaries/Clean/MuniBoundaries_1990_EdoMex.shp"), quiet = TRUE) %>%
  st_transform(4326)

stopifnot(nrow(munis) == 121)

cat("Downloading DEM for", nrow(munis), "municipios...\n")
dem <- get_elev_raster(munis, z = 9, clip = "bbox", src = "aws")
dem <- rast(dem)

tri <- terrain(dem, v = "TRI", neighbors = 8)

cat("Computing area-weighted zonal mean TRI per municipio...\n")
munis$ruggedness_tri <- exact_extract(tri, munis, "mean")

cat("Summary:\n")
print(summary(munis$ruggedness_tri))
cat("NAs:", sum(is.na(munis$ruggedness_tri)), "\n")

df <- munis %>% st_drop_geometry() %>% select(mun_code, municipio = NOM_MUN, ruggedness_tri)

out_dir <- file.path(base_dir, "MuniBoundaries/Clean")
dir.create(out_dir, showWarnings = FALSE)
write_xlsx(list(Main = df), path = file.path(out_dir, "Ruggedness_FINAL.xlsx"))
cat("Saved:", file.path(out_dir, "Ruggedness_FINAL.xlsx"), "\n")
