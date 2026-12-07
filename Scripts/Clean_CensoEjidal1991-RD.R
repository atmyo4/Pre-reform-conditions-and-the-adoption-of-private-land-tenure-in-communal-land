library(readxl)
library(dplyr)
library(writexl)

cuadroA <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean/CensoEjidal1991-RD-Cuadro1A.xlsx", sheet = "DataClean")
cuadroB <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean/CensoEjidal1991-RD-Cuadro1B.xlsx", sheet = "DataClean")
final_path <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean/CensoEjidal1991-RD-FINAL.xlsx"
final_path_exp <- path.expand(final_path)

# Merge cuadroA and cuadroB by municipio; municipios absent from either table
# keep that table's columns as NA rather than being dropped
cuadroA <- cuadroA %>% rename(page_A = page, revisar_A = revisar)
cuadroB <- cuadroB %>% rename(page_B = page, revisar_B = revisar)

df <- full_join(cuadroA, cuadroB, by = "municipio")

# Obtain the number of ejidatarios per nucleus
# ejid_per_nucleus_i = ejidatarios_total_i / ejidos_y_comunidades_i

df <- df %>%
  mutate(ejidatarios_pnucleus = ejidatarios_total / ejidos_comunidades,
         parcelada_share = parcelada_ha / superficie_total_ha * 100,
         # 1 if the municipio has any "no parcelada, uso colectivo" land, 0
         # otherwise (blank/NA in the source table means none)
         uso_colectivo_bin = as.integer(coalesce(no_parcelada_uso_colectivo_ha, 0) > 0),
         ejido_size_ha = superficie_total_ha / ejidos_comunidades)

# mun_code in the current FINAL file was added by hand (this script never
# produces it), so before overwriting: back up the existing file, then
# carry mun_code over to the freshly-built df by matching on municipio
if (file.exists(final_path_exp)) {
  backup_path <- sub("\\.xlsx$", paste0("_backup_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx"), final_path_exp)
  file.copy(final_path_exp, backup_path)
  cat("Backed up the existing FINAL file to:", backup_path, "\n")

  old_supp <- read_excel(final_path_exp, sheet = "Supp")
  if ("mun_code" %in% colnames(old_supp)) {
    mun_code_lookup <- old_supp %>% select(municipio, mun_code) %>% distinct()
    df <- df %>% left_join(mun_code_lookup, by = "municipio") %>% relocate(mun_code)
    unmatched <- df %>% filter(is.na(mun_code)) %>% pull(municipio)
    if (length(unmatched) > 0) {
      cat("No mun_code match from the old file for:", paste(unmatched, collapse = ", "), "\n")
    } else {
      cat("mun_code carried over for all", nrow(df), "municipios.\n")
    }
  }
}

df_main <- df %>%
  select(any_of("mun_code"), municipio, ejidatarios_pnucleus, parcelada_share, uso_colectivo_bin, ejido_size_ha)

write_xlsx(list(Main = df_main, Supp = df), path = final_path)