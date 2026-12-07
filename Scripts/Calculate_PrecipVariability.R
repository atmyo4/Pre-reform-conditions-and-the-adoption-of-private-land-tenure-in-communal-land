library(terra)
library(sf)
library(exactextractr)
library(dplyr)
library(writexl)

# ---------------------------------------------------------------
# Municipality-level precipitation variability: the coefficient of
# variation (sd/mean x100) of annual precipitation across years,
# area-weighted into each municipio's 1990-boundary polygon (same
# 121-municipio set used by ruggedness/MasterDataset.xlsx).
#
# Source: yearly gridded precipitation for Mexico, 1951-2020,
# 20 arc-sec (~600m) resolution (Precipitation/28074998). Computed
# over four windows:
#   1952-1991  "pre-reform"  - pre-adoption climate baseline
#   1992-2007  "adoption"    - the PROCEDE/dominio-pleno adoption period
#   1952-2007  "main"        - pre-reform + adoption combined
#   1952-2020  "robustness"
# 1951 itself isn't available as an individual file (only 1952-2020
# are; the 1951-2020 zip that would include it is corrupted/
# truncated), so every window that would nominally start in 1951
# actually starts in 1952 - column names use the real start year.
# ---------------------------------------------------------------

base_dir   <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets"
precip_dir <- file.path(base_dir, "Precipitation/28074998")

munis <- st_read(file.path(base_dir, "MuniBoundaries/Clean/MuniBoundaries_1990_EdoMex.shp"), quiet = TRUE) %>%
  st_transform(4326)
stopifnot(nrow(munis) == 121)

tif_files <- list.files(precip_dir, pattern = "^yearprecip[0-9]{4}\\.tif$", full.names = TRUE)
years     <- as.integer(gsub(".*yearprecip([0-9]{4})\\.tif$", "\\1", tif_files))

load_cropped <- function(yrs) {
  found   <- years %in% yrs
  missing <- setdiff(yrs, years[found])
  if (length(missing) > 0) cat("  requested but not found:", paste(missing, collapse = ", "), "\n")
  r <- rast(tif_files[found])
  names(r) <- years[found]
  crop(r, vect(munis), snap = "out")
}

compute_cv <- function(yrs, label) {
  cat("\n", label, "- requested", min(yrs), "-", max(yrs), "\n")
  stack <- load_cropped(yrs)
  cat("  using", nlyr(stack), "years:", paste(range(as.integer(names(stack))), collapse = "-"), "\n")
  mean_r <- app(stack, fun = function(x) mean(x, na.rm = TRUE))
  sd_r   <- app(stack, fun = function(x) sd(x, na.rm = TRUE))
  cv_r   <- sd_r / mean_r * 100
  exact_extract(cv_r, munis, "mean")
}

windows <- list(
  precip_cv_1952_1991 = 1951:1991,
  precip_cv_1992_2007 = 1992:2007,
  precip_cv_1952_2007 = 1951:2007,
  precip_cv_1952_2020 = 1951:2020
)

for (nm in names(windows)) {
  munis[[nm]] <- compute_cv(windows[[nm]], nm)
}

cat("\nSummaries:\n")
for (nm in names(windows)) {
  cat(nm, ": "); print(summary(munis[[nm]]))
  cat("  NAs:", sum(is.na(munis[[nm]])), "\n")
}

df <- munis %>% st_drop_geometry() %>% select(mun_code, municipio = NOM_MUN, all_of(names(windows)))

out_dir <- file.path(base_dir, "Precipitation")
write_xlsx(list(Main = df), path = file.path(out_dir, "PrecipVariability_FINAL.xlsx"))
cat("\nSaved:", file.path(out_dir, "PrecipVariability_FINAL.xlsx"), "\n")
