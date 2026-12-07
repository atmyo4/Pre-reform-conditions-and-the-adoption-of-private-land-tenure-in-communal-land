library(readxl)
library(dplyr)
library(writexl)

base_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean"

combined <- read_excel(file.path(base_dir, "Cuadro2AB_digitized.xlsx"), sheet = "Combined")

# Irrigation share of labored land - (solo riego + riego y temporal) hectares,
# over all labored hectares
# Irrigation share of ejidos/comunidades - same idea, by count instead of area
# "-" in the source tables means zero (coalesce to 0), not missing
df <- combined %>%
  mutate(
    irrigation_area_share = (coalesce(riego_ha, 0) + coalesce(riego_temporal_riego_ha, 0)) /
      superficie_labor_ha * 100,
    irrigation_ejidos_share = (coalesce(riego_n, 0) + coalesce(riego_temporal_n, 0)) /
      ejidos_con_labor * 100
  )

# mun_code isn't in Cuadro2AB_digitized.xlsx; pull it in, along with
# superficie_total_ha, from CensoEjidal1991-RD-FINAL.xlsx, which shares the
# same canonical municipio names (both ultimately come from Cuadro1A/1B's
# digitization)
mun_code_lookup <- read_excel(file.path(base_dir, "CensoEjidal1991-RD-FINAL.xlsx"), sheet = "Supp") %>%
  select(municipio, mun_code, superficie_total_ha) %>%
  distinct()

df <- df %>%
  left_join(mun_code_lookup, by = "municipio") %>%
  relocate(mun_code) %>%
  # Share of all ejido land that's in agricultural labor use (as opposed to
  # pasture, forest, urban, etc.)
  mutate(cultivated_land_share = superficie_labor_ha / superficie_total_ha * 100)

unmatched <- df %>% filter(is.na(mun_code)) %>% pull(municipio)
if (length(unmatched) > 0) {
  cat("No mun_code match for:", paste(unmatched, collapse = ", "), "\n")
} else {
  cat("mun_code matched for all", nrow(df), "municipios.\n")
}

df_main <- df %>%
  select(mun_code, municipio, irrigation_area_share, irrigation_ejidos_share, cultivated_land_share)

write_xlsx(list(Main = df_main, Supp = df),
           path = file.path(base_dir, "IrrigationShare_FINAL.xlsx"))
cat("Saved:", file.path(base_dir, "IrrigationShare_FINAL.xlsx"), "\n")
