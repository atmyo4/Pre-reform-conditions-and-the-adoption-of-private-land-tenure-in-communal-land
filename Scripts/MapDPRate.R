library(sf)
library(readxl)
library(dplyr)
library(stringi)
library(ggplot2)

################################################################################
# Map dominio-pleno adoption rate (dp_rate) by municipio, Estado de Mexico.
#
# Municipio boundaries come from GADM (https://gadm.org) level-2 polygons for
# Mexico, cached locally at Datasets/Maps/gadm41_MEX.gpkg (downloaded once;
# re-download from https://geodata.ucdavis.edu/gadm/gadm4.1/gpkg/gadm41_MEX.gpkg
# if this file is missing). GADM has no numeric municipio code for Mexico, so
# the join to MasterDataset.xlsx is by name (lowercase, accent-stripped) - this
# matches cleanly for 120 of 121 municipios; the one exception is GADM's
# official long form "Acambay de Ruiz Castaneda" vs. this project's "acambay".
################################################################################

base_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets"
norm_name <- function(x) stri_trans_general(tolower(trimws(x)), "Latin-ASCII")

edomex_map <- st_read(file.path(base_dir, "Maps/gadm41_MEX.gpkg"), layer = "ADM_ADM_2", quiet = TRUE) %>%
  filter(NAME_1 == "México") %>%
  mutate(municipio = norm_name(NAME_2),
         municipio = dplyr::recode(municipio, "acambay de ruiz castaneda" = "acambay"))

master <- read_excel(file.path(base_dir, "MasterDataset.xlsx"), sheet = "DataRaw") %>%
  select(municipio, dp_rate)

map_data <- edomex_map %>%
  left_join(master, by = "municipio")

cat("Municipios with no dp_rate match:", sum(is.na(map_data$dp_rate)), "of", nrow(map_data), "\n")

p <- ggplot(map_data) +
  geom_sf(aes(fill = dp_rate), color = "white", linewidth = 0.1) +
  scale_fill_viridis_c(name = "dp_rate", labels = scales::percent, na.value = "grey80") +
  labs(title = "Dominio pleno adoption rate by municipio MERGE MUNICIPIOS THAT WERE CREATED AFTER 1900",
       subtitle = "Estado de México, 2007") +
  theme_void()

print(p)

ggsave(file.path(base_dir, "Maps/dp_rate_map.png"), p, width = 8, height = 7, dpi = 300)
