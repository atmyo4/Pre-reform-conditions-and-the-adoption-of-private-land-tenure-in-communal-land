library(readxl)
library(dplyr)
library(writexl)

# Main: the curated result (mun_code, municipio, the 4 computed shares, and
# the 3 raw Cuadro22 columns the task asked to carry through as-is).
# Supp: every column actually used to get there - both the raw/face-value
# inputs and the shares computed from them.

################################################################################
# Build Organizacion_FINAL.xlsx: municipio-level organization metrics for the
# 1991 VII Censo Ejidal, combining the two digitized organization tables
# (Cuadro22 = external organization, Cuadro23A = internal/sector organization)
# with ejidatarios_total from CensoEjidal1991-RD-Cuadro1B.
#
# All three sources already share the same uppercase, accent-free municipio
# naming convention (traced back to CensoEjidal1991-RD-FINAL in every case),
# so the merge is a straightforward join on that name.
################################################################################

base_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean"

norm_muni <- function(x) {
  x <- toupper(trimws(x))
}

# Cuadro23A: group/sector organization - groups_per_nucleus, int_assoc_share,
# and integrantes (needed for participation_share below)
df23A <- read_excel(file.path(base_dir, "Cuadro23A_digitized.xlsx"), sheet = "DataClean") %>%
  mutate(municipio = norm_muni(municipio),
         groups_per_nucleus = cantidad_sectores_grupos / nucleos_total,
         int_assoc_share = ejidos_con_sectores / nucleos_total * 100) %>%
  select(municipio, cantidad_sectores_grupos, ejidos_con_sectores, integrantes,
         groups_per_nucleus, int_assoc_share)

# Cuadro1B: ejidatarios_total, needed as the denominator for participation_share
df1B <- read_excel(file.path(base_dir, "CensoEjidal1991-RD-Cuadro1B.xlsx"), sheet = "DataClean") %>%
  mutate(municipio = norm_muni(municipio)) %>%
  select(municipio, ejidatarios_total)

# Cuadro22: external organization - ext_assoc_share, plus the raw
# nucleos_total/union_de_ejidos/aric columns to carry through as-is
df22 <- read_excel(file.path(base_dir, "Cuadro22_digitized.xlsx"), sheet = "DataClean") %>%
  mutate(municipio = norm_muni(municipio),
         ext_assoc_share = asociados_total / nucleos_total * 100) %>%
  select(municipio, nucleos_total, union_de_ejidos, aric, asociados_total, ext_assoc_share)

# Row order and mun_code: CensoEjidal1991-RD-FINAL's own municipio order
canon <- read_excel(file.path(base_dir, "CensoEjidal1991-RD-FINAL.xlsx"), sheet = "Supp") %>%
  mutate(municipio = norm_muni(municipio)) %>%
  select(mun_code, municipio)

all_data <- canon %>%
  left_join(df23A, by = "municipio") %>%
  left_join(df1B, by = "municipio") %>%
  left_join(df22, by = "municipio") %>%
  mutate(participation_share = integrantes / ejidatarios_total * 100)

Main <- all_data %>%
  select(mun_code, municipio, groups_per_nucleus, int_assoc_share, participation_share,
         ext_assoc_share, nucleos_total, union_de_ejidos, aric)

Supp <- all_data %>%
  select(mun_code, municipio,
         cantidad_sectores_grupos, ejidos_con_sectores, nucleos_total, groups_per_nucleus, int_assoc_share,
         integrantes, ejidatarios_total, participation_share,
         asociados_total, ext_assoc_share,
         union_de_ejidos, aric)

write_xlsx(list(Main = Main, Supp = Supp),
           path = file.path(base_dir, "Organizacion_FINAL.xlsx"))
