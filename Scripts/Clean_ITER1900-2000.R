library(writexl)
library(readxl)
library(dplyr)
library(stringi)

ITER1990 <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/ITER_EDOMEX_15XLS90.xls")
ITER2000 <- read.csv("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/cgpv2000_iter_15/conjunto_de_datos/cgpv2000_iter_15.csv")
cabeceras <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/cabecerasMunicipales_digitized.xlsx")

ITER1990 <- ITER1990 %>% 
  select(ENTIDAD, NOM_ENT, MUN, NOM_MUN, LOC, NOM_LOC, LONGITUD, LATITUD, P_TOTAL) %>% 
  filter(LOC == "0001")

ITER2000 <- ITER2000 %>%
  select(entidad, nom_ent, mun, nom_mun, loc, nom_loc, longitud, latitud, altitud) %>%
  filter(loc == "1")

# Homogenize names (lowercase, strip accents) so locality/cabecera names can be compared
norm <- function(x) stri_trans_general(tolower(trimws(x)), "Latin-ASCII")

ITER1990 <- ITER1990 %>%
  mutate(mun_code = sprintf("%03d", as.integer(MUN)), loc_name = norm(NOM_LOC), NOM_MUN = norm(NOM_MUN)) %>%
  select(mun_code, NOM_MUN, LOC, loc_name, P_TOTAL) %>%
  rename_with(tolower)

ITER2000 <- ITER2000 %>%
  mutate(mun_code = sprintf("%03d", as.integer(mun)), loc_name = norm(nom_loc), nom_mun = norm(nom_mun)) %>%
  select(mun_code, nom_mun, loc, loc_name, longitud, latitud, altitud) %>%
  rename_with(tolower)

cabeceras <- cabeceras %>%
  mutate(mun_code = `CLAVE MUNICIPAL`, cabecera_name = norm(`CABECERA MUNICIPAL`)) %>%
  select(mun_code, MUNICIPIO, cabecera_name, POBLACION) %>%
  rename_with(tolower)

# Compare loc == 1/0001 locality name against the cabecera name, by municipio code
chk1990 <- inner_join(ITER1990, cabeceras, by = "mun_code") %>%
  mutate(match = loc_name == cabecera_name) %>% 
  filter(match == FALSE)

chk2000 <- inner_join(ITER2000, cabeceras, by = "mun_code") %>%
  mutate(match = loc_name == cabecera_name) %>%
  filter(match == FALSE)

chk1990_2000 <- inner_join(
  ITER1990 %>% rename(loc_name_1990 = loc_name, nom_mun_1990 = nom_mun, loc_1990 = loc),
  ITER2000 %>% rename(loc_name_2000 = loc_name, nom_mun_2000 = nom_mun, loc_2000 = loc),
  by = "mun_code"
) %>%
  mutate(match = loc_name_1990 == loc_name_2000) %>%
  filter(!match)

# Having manually confirmed loc == 1/0001 is the cabecera in every case despite the
# name differences, homogenize by adopting cabeceras$cabecera_name (one curated row
# per municipio) as the single canonical locality name, attached via mun_code
ITER1990 <- ITER1990 %>%
  left_join(cabeceras %>% select(mun_code, cabecera_name), by = "mun_code") %>%
  rename(loc_name_std = cabecera_name)

ITER2000 <- ITER2000 %>%
  left_join(cabeceras %>% select(mun_code, cabecera_name), by = "mun_code") %>%
  rename(loc_name_std = cabecera_name)

# Merge ITER1990 and ITER2000 by mun_code; the municipio with no 1990 counterpart
# (mun_code 122, created after 1990) is kept with NA in ITER1990's columns.
# loc_name_std is identical on both sides (same canonical source), so it is kept
# only from ITER2000, which covers all 122 municipios.
ITER_FINAL <- full_join(
  ITER1990 %>% rename(loc_name_1990 = loc_name, nom_mun_1990 = nom_mun, loc_1990 = loc) %>% select(-loc_name_std),
  ITER2000 %>% rename(loc_name_2000 = loc_name, nom_mun_2000 = nom_mun, loc_2000 = loc),
  by = "mun_code"
)

# Municipio with no counterpart in the 1990 dataset
cat("Municipio absent from the 1990 dataset:\n")
print(ITER_FINAL %>% filter(is.na(loc_name_1990)) %>% select(mun_code, nom_mun_2000, loc_name_std))

write_xlsx(list(Main = ITER_FINAL),
           path = "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/ITER_EDOMEX_LONGLAT_FINAL.xlsx")