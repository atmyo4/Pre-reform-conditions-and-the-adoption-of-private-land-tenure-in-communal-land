library(sf)
library(dplyr)

# ---------------------------------------------------------------
# INEGI's 1995 municipal boundaries (mgm1995) already match this
# project's 1990-era municipio set for every post-1990 split except
# one: Valle de Chalco Solidaridad (122) had already split off from
# Chalco (25) by 1994, a year before this file's vintage, while
# Luvianos, San Jose del Rincon and Tonanitla didn't exist yet. So
# the only merge still needed is:
#   122 Valle de Chalco Solidaridad -> 025 Chalco
# giving the full 121-municipio 1990 scheme used by almost every
# other source in this project (dp_rate, CensoEjidal1991-RD, etc.).
# ---------------------------------------------------------------

base_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/MuniBoundaries"
shp_path <- file.path(base_dir, "MuniBoundaries/mgm1995/Municipios_1995.shp")
out_dir  <- file.path(base_dir, "Clean")
dir.create(out_dir, showWarnings = FALSE)

munis <- st_read(shp_path, quiet = TRUE) %>%
  filter(CVE_ENT == "15") %>%
  mutate(mun_code = as.integer(CVE_MUN))

stopifnot(nrow(munis) == 122)

munis <- munis %>%
  mutate(mun_code_1990 = if_else(mun_code == 122L, 25L, mun_code))

merged <- munis %>%
  group_by(mun_code_1990) %>%
  summarise(NOM_MUN = NOM_MUN[which.max(mun_code_1990 == mun_code)], .groups = "drop") %>%
  rename(mun_code = mun_code_1990)

cat("Municipios before merge:", nrow(munis), "\n")
cat("Municipios after merge: ", nrow(merged), "\n")
cat("  122 -> 25 :",
    munis$NOM_MUN[munis$mun_code == 122], "->",
    merged$NOM_MUN[merged$mun_code == 25], "\n")

st_write(merged, file.path(out_dir, "MuniBoundaries_1990_EdoMex.shp"),
         delete_layer = TRUE, quiet = TRUE)
cat("\nSaved:", file.path(out_dir, "MuniBoundaries_1990_EdoMex.shp"), "\n")
