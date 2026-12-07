library(sf)
library(readxl)
library(dplyr)
library(ggplot2)
library(scales)

################################################################################
# Seven choropleth maps of Estado de Mexico for the paper (Map 1-4 are the
# ones named in the Data and Methods text; 5-7 are supplementary):
#   1. Variation in the adoption of full ownership (dp_rate)
#   2. PROCEDE certification / measured coverage (share_meas)
#   3. Indigenous-language use (indigenous_monolingual_share)
#   4. Proximity to Mexico City - driving distance to the Zocalo
#      (driving_dist_km). Toluca was tried as a second reference city (the
#      nearer of the two) but dropped - Toluca proximity doesn't capture
#      urbanization pressure the way CDMX proximity does
#   5. Migration - share born in another state (mig_other_state_share)
#   6. Average ejido size, hectares per nucleo (ejido_size_ha) - log10 scale,
#      since size is extremely right-skewed (max/min ratio over 400)
#   7. Number of agrarian nuclei per municipio (n_nuc) - log10 scale, same
#      reason (one municipio has 97, the median is 7)
#   11. Comunidad share (share of nuclei that are agrarian comunidades,
#       rather than ejidos) - map9/map10 are parcelization and pop. growth
#
# Boundaries are MuniBoundaries_1990_EdoMex.shp (121 municipios), the same
# 1990-vintage, merged-boundary shapefile used throughout the rest of the
# pipeline (Calculate_Ruggedness.R, Calculate_PrecipVariability.R, etc.) -
# built by Merge_MuniBoundaries_1990.R, which already merges every
# municipio created after 1990 into its 1990 parent (Luvianos->Tejupilco,
# San Jose del Rincon->San Felipe del Progreso, Tonanitla->Jaltenco, and
# Valle de Chalco Solidaridad->Chalco). The join to MasterDataset.xlsx is by
# mun_code, which is already on this 1990 basis, so no name matching or
# further merging is needed here.
################################################################################

data_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets"
out_dir  <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Analysis/Maps"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

munis <- st_read(file.path(data_dir, "MuniBoundaries/Clean/MuniBoundaries_1990_EdoMex.shp"), quiet = TRUE) %>%
  st_transform(4326)
stopifnot(nrow(munis) == 121)

master <- read_excel(file.path(data_dir, "MasterDataset.xlsx"), sheet = "DataRaw") %>%
  select(mun_code, dp_rate, share_meas, indigenous_monolingual_share, driving_dist_km,
         mig_other_state_share, ejido_size_ha, n_nuc, parcelada_share, growth_i,
         Comunidad_share, indigenous_bilingual_share)

map_data <- munis %>% left_join(master, by = "mun_code")
cat("Municipios with no match:", sum(is.na(map_data$dp_rate)), "of", nrow(map_data), "\n")

# Reference points marked on every map - the two cities driving distance is
# measured to: the Mexico City Zocalo and the Toluca municipal seat
cities <- data.frame(
  city = c("Mexico City (Zocalo)", "Toluca"),
  lon  = c(-99.1332, -99.6568),
  lat  = c(19.4326, 19.2926)
)
cities_sf <- st_as_sf(cities, coords = c("lon", "lat"), crs = 4326)

# North arrow, positioned in the upper-right of the map extent (no ggspatial
# dependency - just a manual arrow + "N" label sized off the map's own bbox)
bbox <- st_bbox(munis)
arrow_x   <- bbox[["xmax"]] - 0.06 * (bbox[["xmax"]] - bbox[["xmin"]])
arrow_y0  <- bbox[["ymin"]] + 0.88 * (bbox[["ymax"]] - bbox[["ymin"]])
arrow_y1  <- arrow_y0 + 0.06 * (bbox[["ymax"]] - bbox[["ymin"]])
label_y   <- arrow_y1 + 0.03 * (bbox[["ymax"]] - bbox[["ymin"]])

make_map <- function(fill_var, title, legend_name, labels_fun = waiver(), palette_dir = 1,
                     trans = "identity", diverging = FALSE) {
  has_na <- any(is.na(map_data[[fill_var]]))

  p <- ggplot(map_data) +
    geom_sf(aes(fill = .data[[fill_var]]), color = "white", linewidth = 0.1)

  p <- if (diverging) {
    # Centered at 0 - shrinking vs. growing municipios are qualitatively
    # different, so a diverging scale reads better than a sequential one
    lim <- max(abs(map_data[[fill_var]]), na.rm = TRUE)
    p + scale_fill_gradient2(name = legend_name, labels = labels_fun, na.value = "grey80",
                              low = "darkred", mid = "white", high = "darkgreen",
                              midpoint = 0, limits = c(-lim, lim))
  } else {
    p + scale_fill_viridis_c(name = legend_name, labels = labels_fun, na.value = "grey80",
                              direction = palette_dir, trans = trans)
  }

  if (has_na) {
    # Continuous fill scales don't auto-add an NA swatch to the colorbar, so
    # fake a second, invisible-on-the-map legend via the shape aesthetic,
    # just to get a labeled grey square into the legend area
    na_dummy <- data.frame(x = bbox[["xmin"]], y = bbox[["ymin"]], lab = "No data")
    p <- p +
      geom_point(data = na_dummy, aes(x = x, y = y, shape = lab), alpha = 0, inherit.aes = FALSE) +
      scale_shape_manual(name = NULL, values = c("No data" = 22)) +
      guides(shape = guide_legend(override.aes = list(alpha = 1, fill = "grey80", color = "black", size = 4)))
  }

  p +
    geom_sf(data = cities_sf, shape = 21, fill = "red", color = "black", size = 2) +
    geom_sf_label(data = cities_sf, aes(label = city), nudge_y = 0.055, size = 3,
                  linewidth = 0.3, fill = "white", color = "black") +
    annotate("segment", x = arrow_x, xend = arrow_x, y = arrow_y0, yend = arrow_y1,
             arrow = arrow(length = unit(0.15, "inches"), type = "closed"), linewidth = 0.8) +
    annotate("text", x = arrow_x, y = label_y, label = "N", fontface = "bold", size = 4.5) +
    labs(title = title, subtitle = "Estado de Mexico, 1990 municipio boundaries (post-1990 splits merged)") +
    theme_void() +
    theme(plot.background  = element_rect(fill = "white", colour = NA),
          legend.background = element_rect(fill = "white", colour = NA))
}

# ---- Map 1: variation in the adoption of full ownership --------------------
p1 <- make_map("dp_rate", "Adoption of full ownership (dominio pleno)", "dp_rate",
               labels_fun = percent)
ggsave(file.path(out_dir, "map1_dp_rate.png"), p1, width = 8, height = 7, dpi = 300, bg = "white")

# ---- Map 2: PROCEDE certification (measured) --------------------------------
p2 <- make_map("share_meas", "PROCEDE certification (share of nuclei measured)", "share_meas",
               labels_fun = percent)
ggsave(file.path(out_dir, "map2_share_meas.png"), p2, width = 8, height = 7, dpi = 300, bg = "white")

# ---- Map 3: indigenous-language use -----------------------------------------
p3 <- make_map("indigenous_monolingual_share", "Indigenous-language use (monolingual, no Spanish)",
               "% of pop. 5+")
ggsave(file.path(out_dir, "map3_indigenous_share.png"), p3, width = 8, height = 7, dpi = 300, bg = "white")

# ---- Map 4: proximity to Mexico City -----------------------------------------
p4 <- make_map("driving_dist_km", "Proximity to Mexico City (driving distance to the Zocalo, km)",
               "km", palette_dir = -1)
ggsave(file.path(out_dir, "map4_driving_dist.png"), p4, width = 8, height = 7, dpi = 300, bg = "white")

# ---- Map 5: migration (share born in another state) -------------------------
p5 <- make_map("mig_other_state_share", "In-migration (share born in another state)", "% of pop.",
               labels_fun = label_number(suffix = "%"))
ggsave(file.path(out_dir, "map5_migration.png"), p5, width = 8, height = 7, dpi = 300, bg = "white")

# ---- Map 6: average ejido size (hectares per nucleo) -------------------------
p6 <- make_map("ejido_size_ha", "Average ejido size (hectares per nucleo)", "hectares",
               labels_fun = label_number(big.mark = ","), trans = "log10")
ggsave(file.path(out_dir, "map6_ejido_size.png"), p6, width = 8, height = 7, dpi = 300, bg = "white")

# ---- Map 7: number of agrarian nuclei per municipio --------------------------
p7 <- make_map("n_nuc", "Number of agrarian nuclei per municipio", "n_nuc",
               trans = "log10")
ggsave(file.path(out_dir, "map7_n_nuc.png"), p7, width = 8, height = 7, dpi = 300, bg = "white")


# ---- Map 9: parcelization (share of ejido land parceled, 1991) --------------
# (numbered 9, not 8 - map8 is the context/neighboring-states map in
# Create_ContextMap.R)
p9 <- make_map("parcelada_share", "Parcelization (share of ejido land parceled, 1991)", "parcelada_share",
               labels_fun = label_number(suffix = "%"))
ggsave(file.path(out_dir, "map9_parcelization.png"), p9, width = 8, height = 7, dpi = 300, bg = "white")


# ---- Map 10: population growth -----------------------------------------------
p10 <- make_map("growth_i", "Population growth", "growth_i",
                labels_fun = percent, diverging = TRUE)
ggsave(file.path(out_dir, "map10_pop_growth.png"), p10, width = 8, height = 7, dpi = 300, bg = "white")

# ---- Map 11: comunidad share (share of nuclei that are agrarian comunidades,
#      not ejidos) ------------------------------------------------------------
p11 <- make_map("Comunidad_share", "Agrarian comunidades (share of nuclei that are comunidades, not ejidos)",
                "Comunidad_share", labels_fun = label_number(suffix = "%"))
ggsave(file.path(out_dir, "map11_comunidad_share.png"), p11, width = 8, height = 7, dpi = 300, bg = "white")

# ---- Map 12: bilingual indigenous-language share ----------------------------
p12 <- make_map("indigenous_bilingual_share", "Indigenous-language use (bilingual, Spanish + indigenous language)",
                "% of pop. 5+")
ggsave(file.path(out_dir, "map12_indigenous_bilingual.png"), p12, width = 8, height = 7, dpi = 300, bg = "white")

cat("Saved 11 maps to", out_dir, "\n")
