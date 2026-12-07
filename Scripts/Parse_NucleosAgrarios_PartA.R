library(pdftools)
library(dplyr)
library(stringi)
library(writexl)

################################################################################
# Digitize Cuadro 2.1.1 ("Nucleos agrarios de la entidad y con cartografia
# entregada para su certificacion y titulacion por municipio") from
# Nucleos_agrarios_Tabulados_basicos_por_muni_PartA.pdf. The table is a plain
# two-column (TOTAL* / CON CARTOGRAFIA ENTREGADA) list by municipio spread
# across 2 pages; pdftools extracts it as fixed-width text, so each data row
# is recovered with a regex rather than OCR.
################################################################################

pdf_path <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal2007/TabuladosBasicos/Núcleos_agrarios_Tabulados_básicos_por_muni_PartA.pdf"
txt <- pdf_text(pdf_path)
lines <- unlist(strsplit(txt, "\n"))

# Municipio name, then two right-aligned number fields (a number field may
# contain an embedded space as a thousands separator, e.g. "1 136")
row_pattern <- "^\\s*([A-Za-zÁÉÍÓÚÑáéíóúñ,\\. ]+?)\\s{2,}([0-9][0-9 ]*[0-9]|[0-9])\\s{2,}([0-9][0-9 ]*[0-9]|[0-9])\\s*$"
matches <- regmatches(lines, regexec(row_pattern, lines))
hits <- Filter(function(x) length(x) == 4, matches)

DataRaw <- do.call(rbind, lapply(hits, function(x) {
  data.frame(
    municipio = trimws(x[2]),
    nucleos_total = as.integer(gsub("[^0-9]", "", x[3])),
    nucleos_cartografia = as.integer(gsub("[^0-9]", "", x[4])),
    stringsAsFactors = FALSE
  )
}))

# Sanity check: municipio rows (excluding the state-wide total row) should
# sum to the "ESTADO DE MEXICO" row printed at the top of the table
state_row <- DataRaw %>% filter(municipio == "ESTADO DE MEXICO")
muni_sum <- DataRaw %>% filter(municipio != "ESTADO DE MEXICO") %>%
  summarise(nucleos_total = sum(nucleos_total), nucleos_cartografia = sum(nucleos_cartografia))
stopifnot(state_row$nucleos_total == muni_sum$nucleos_total,
          state_row$nucleos_cartografia == muni_sum$nucleos_cartografia)

# Homogenize municipio names (lowercase, strip accents), consistent with the
# convention used elsewhere in this project
norm <- function(x) stri_trans_general(tolower(trimws(x)), "Latin-ASCII")

# Some names are printed inverted for alphabetical sorting, e.g. "Oro, El"
# and "Paz, La" -> reorder "LASTPART, FIRSTPART" to "FIRSTPART LASTPART"
# ("Oro, El" -> "El Oro", "Paz, La" -> "La Paz")
fix_comma_name <- function(x) {
  ifelse(grepl(",", x),
         trimws(paste(trimws(sub(".*,", "", x)), trimws(sub(",.*", "", x)))),
         x)
}

# Drop any remaining punctuation and collapse repeated spaces
clean_name <- function(x) {
  x <- gsub("[^a-z0-9 ]", "", x)
  gsub(" +", " ", trimws(x))
}

DataClean <- DataRaw %>%
  filter(municipio != "ESTADO DE MEXICO") %>%
  mutate(municipio = clean_name(norm(fix_comma_name(municipio))))

write_xlsx(list(DataRaw = DataRaw, DataClean = DataClean),
           path = "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal2007/TabuladosBasicos/NucleosAgrarios_Cuadro2.1.1_digitized.xlsx")
