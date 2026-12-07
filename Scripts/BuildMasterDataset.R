library(readxl)
library(dplyr)
library(stringi)
library(writexl)

################################################################################
# Build the master municipio-level dataset for the dominio-pleno paper.
#
# Which variable comes from which source is listed explicitly below in
# source_vars, instead of being driven by Tracker.xlsx - the tracker's Var
# name/File cells kept getting cleared or edited, breaking this script every
# time. To add or drop a variable now, just add/remove its name in the right
# source_vars entry (and, if it should also be in DataClean, in
# data_clean_vars) - no tracker bookkeeping required.
#
# DataRaw: every variable listed in source_vars.
# DataClean: only the variables listed in data_clean_vars.
#
# Each *_FINAL file carries a municipal code column, so the merge key is
# that code converted to integer (not the municipio name) - this avoids the
# naming-convention mismatches found earlier. CPyV90_Mex_Municipal_Indicators
# _FINAL's own key ("muni_key") is already a plain integer (no leading
# zeros), while every other file's ("mun_code") is a zero-padded string
# ("001"); as.integer() on both puts them on the same footing. Municipio
# display names all come from a single source - INEGI's official 2010
# municipal catalog (01_01B_MUNICIPAL_15.xls), covering all 125 current
# municipios, codes 1-125 with no gaps - rather than from any of the
# *_FINAL files, so names never depend on which of those happened to have
# a given municipio. Municipios missing from a given source are left as NA
# in that source's columns.
################################################################################

base_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets"

load_source <- function(path, sheet, key_col) {
  d <- read_excel(path, sheet = sheet)
  d$mun_code <- as.integer(d[[key_col]])
  d
}

data_EdoMX <- load_source(file.path(base_dir, "censoejidal2007/EdoMX_CensoEjidal2007_FINAL.xlsx"),
                           "Data", "mun_code")
data_CPyV90 <- load_source(file.path(base_dir, "censopobyviv1990/CPyV90_Mex_Municipal_Indicators_FINAL.xlsx"),
                            "Supp", "muni_key")
data_DrivingDist <- load_source(file.path(base_dir, "ITER1990-2000/DrivingDist_FINAL.xlsx"),
                                 "Supp", "mun_code")
data_Comunidades <- load_source(file.path(base_dir, "censoejidal1991/ComunidadesShare_Final.xlsx"),
                                 "Ejidos por Municipio", "mun_code")
data_ITERlonglat <- load_source(file.path(base_dir, "ITER1990-2000/ITER_EDOMEX_LONGLAT_FINAL.xlsx"),
                                 "Main", "mun_code")
data_PopGrowth <- load_source(file.path(base_dir, "ITER1990-2000/PopGrowth_FINAL.xlsx"),
                               "Main", "mun_code")
data_CEJ1991RD <- load_source(file.path(base_dir, "censoejidal1991_RD/Clean/CensoEjidal1991-RD-FINAL.xlsx"),
                               "Supp", "mun_code")
data_Organizacion <- load_source(file.path(base_dir, "censoejidal1991_RD/Clean/Organizacion_FINAL.xlsx"),
                                  "Main", "mun_code")
data_IrrigationShare <- load_source(file.path(base_dir, "censoejidal1991_RD/Clean/IrrigationShare_FINAL.xlsx"),
                                     "Main", "mun_code")
data_Ruggedness <- load_source(file.path(base_dir, "MuniBoundaries/Clean/Ruggedness_FINAL.xlsx"),
                                "Main", "mun_code")
data_PrecipVariability <- load_source(file.path(base_dir, "Precipitation/PrecipVariability_FINAL.xlsx"),
                                       "Main", "mun_code")
data_EuclideanDist <- load_source(file.path(base_dir, "ITER1990-2000/EuclideanDistance_FINAL.xlsx"),
                                   "Main", "mun_code")

# Every variable this script pulls into DataRaw, grouped by its source
# data frame. Add a variable by adding its name to the right vector; drop
# one by removing it. Nothing else in this script needs to change.
source_vars <- list(
  data_EdoMX = c("dp_rate", "share_meas", "n_nuc", "n_meas", "n_dp"),
  data_CEJ1991RD = c("ejidatarios_pnucleus", "parcelada_share", "superficie_total_ha", "uso_colectivo_bin", "ejido_size_ha"),
  data_CPyV90 = c("mig_other_state_share", "mig_abroad_share",
                   "indigenous_bilingual_share", "indigenous_monolingual_share", "pct_rural_2500_i",
                   "primary_sector_share", "literacy_rate", "sexratio_20_44_i"),
  data_DrivingDist = c("driving_dist_km"),
  data_Comunidades = c("Comunidad_share"),
  data_ITERlonglat = c("altitud"),
  data_PopGrowth = c("growth_i"),
  data_Organizacion = c("groups_per_nucleus", "int_assoc_share", "participation_share",
                         "ext_assoc_share", "union_de_ejidos", "aric"),
  data_IrrigationShare = c("irrigation_area_share", "irrigation_ejidos_share", "cultivated_land_share"),
  data_Ruggedness = c("ruggedness_tri"),
  data_PrecipVariability = c("precip_cv_1952_1991", "precip_cv_1992_2007",
                              "precip_cv_1952_2007", "precip_cv_1952_2020"),
  data_EuclideanDist = c("dist_zocalo_km")
)

# Variables that should also appear in DataClean (a subset of the names
# above, plus mun_code/municipio which are always included)
data_clean_vars <- c("dp_rate", "n_meas", "n_dp","ejidatarios_pnucleus", "mig_other_state_share",
                      "indigenous_monolingual_share", "parcelada_share", "primary_sector_share",
                      "driving_dist_km", "Comunidad_share",
                      "groups_per_nucleus", "int_assoc_share", "participation_share",
                      "irrigation_area_share", "cultivated_land_share",
                      "ruggedness_tri",
                      "precip_cv_1952_2007",
                      "ejido_size_ha")

# Pull one (mun_code, value) table per variable from its registered source
var_tables <- lapply(names(source_vars), function(src_name) {
  src <- get(src_name)
  lapply(source_vars[[src_name]], function(var_name) {
    data.frame(mun_code = src$mun_code, value = src[[var_name]]) %>%
      rename(!!var_name := value)
  })
})
var_tables <- unlist(var_tables, recursive = FALSE)

# Merge every variable by the integer municipal code; municipios missing
# from a given source stay NA in that variable's column
DataRaw_values <- Reduce(function(x, y) full_join(x, y, by = "mun_code"), var_tables)

# Municipio display names: INEGI's official 2010 municipal catalog, the one
# source that unambiguously covers every current municipio. Each municipio
# appears as two rows ("Localidades"/"Poblacion" under Desglose) with the
# code+name packed into one "NNN Name" text field, e.g. "001 Acambay"
catalog_raw <- read_excel(file.path(base_dir, "ITER1990-2000/01_01B_MUNICIPAL_15.xls"), col_names = FALSE, skip = 7)[, 1:4]
names(catalog_raw) <- c("entidad", "municipio_raw", "desglose", "value")

names_lookup <- catalog_raw %>%
  filter(municipio_raw != "Total") %>%
  distinct(municipio_raw) %>%
  transmute(mun_code = as.integer(substr(municipio_raw, 1, 3)),
            municipio = stri_trans_general(tolower(trimws(substr(municipio_raw, 5, nchar(municipio_raw)))), "Latin-ASCII"))

DataRaw <- names_lookup %>%
  full_join(DataRaw_values, by = "mun_code") %>%
  arrange(mun_code) %>%
  filter(mun_code != 125 & mun_code != 124 & mun_code != 123 & mun_code != 122)

DataClean <- DataRaw %>%
  select(mun_code, municipio, all_of(data_clean_vars))

write_xlsx(list(DataRaw = DataRaw, DataClean = DataClean),
           path = file.path(base_dir, "MasterDataset.xlsx"))
