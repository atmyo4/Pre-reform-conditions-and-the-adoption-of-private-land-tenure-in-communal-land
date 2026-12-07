library(pdftools)
library(stringi)
library(readxl)
library(dplyr)
library(writexl)

################################################################################
# Digitize Cuadro 23A ("Ejidos y comunidades agrarias, segun tipo de
# organizacion interna de los ejidatarios o comuneros, por municipio" - the
# "sectores o grupos de produccion agropecuaria o forestal" half of the
# internal-organization table) from the 1991 VII Censo Ejidal, Estado de
# Mexico.
#
# Same approach as parse_Cuadro22.R: pdftools::pdf_data() gives each word's
# real page (x, y) coordinates, which this groups into rows by y and
# assigns to columns by x position relative to that page's own header
# anchors - not by left-to-right token order, since a column can be
# rendered with nothing printed at all (no dash) when it is 0, so counting
# visible tokens in order would misassign a later column's value into an
# earlier, actually-empty one.
#
# Validation: column 1 (ejidos y comunidades agrarias) is already known for
# this exact 1991 census from CensoEjidal1991-RD-FINAL, so every row's
# first parsed value is checked against it, and ejidos_con_sectores (c3) is
# checked to never exceed total_organizacion_sectores (c2), since c3 counts
# a subset of what c2 totals.
################################################################################

path <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Original/Estado de México.Resultados definitivos.VII Censo Ejidal-Cuadro23A.pdf"
pages_data <- pdf_data(path)

noise_words <- c(
  "Ejidos", "y", "comunidades", "agrarias", ",", "según", "tipo", "de",
  "organización", "interna", "los", "ejidatarios", "o", "comuneros", "comuneros,", "por",
  "municipio", "Continúa", "Continuación", "Conclusión",
  "MUNICIPΙΟ", "CON", "ORGANIZACION", "AGRARIA", "EJIDOS", "Y", "COMUNIDADES",
  "TIPO", "DE", "TOTAL", "AGRARIAS", "SECTORES", "O", "GRUPOS", "PRODUCCION",
  "AGROPECUARIA", "FORESTAL", "CANTIDAD", "INTEGRANTES", "INTERNA",
  "INEGI", "Censo", "México", "definitivos", "II", "jidal", "stado",
  "1991", "Resultados", "VII", "Ejidal.", "Estado", ".",
  "sultados", "esultados", "994", "E", "r", "V", ":", ".:Vr", "Vr"
)
# "AGRARIAS"/"EJIDOS" repeat as both a header word and (sometimes) leftover
# OCR noise; the real header anchors are located below via x-position
# before any of these words are stripped out.

# find_anchor picks the leftmost occurrence of a header word that is still
# to the right of the previous column's anchor, since several header words
# repeat (e.g. "AGRARIAS" labels both column 1 and, lower down, column 3)
find_anchor <- function(hdr, word, min_x = -Inf) {
  cands <- hdr$x[hdr$text == word]
  cands <- cands[cands > min_x]
  if (length(cands) == 0) return(NA)
  min(cands)
}

get_bounds <- function(hdr) {
  c1 <- find_anchor(hdr, "AGRARIAS")
  c2 <- find_anchor(hdr, "TOTAL", c1)
  c3 <- find_anchor(hdr, "EJIDOS", c2)
  c4 <- find_anchor(hdr, "CANTIDAD", c3)
  c5 <- find_anchor(hdr, "INTEGRANTES", c4)
  col_x <- c(c1, c2, c3, c4, c5)
  c(0, (col_x[-5] + col_x[-1]) / 2, Inf)
}

records <- list()
for (pg in seq_along(pages_data)) {
  d <- pages_data[[pg]]
  bounds <- get_bounds(d)

  cuadro_y <- d$y[d$text == "CUADRO"]
  if (length(cuadro_y) > 0) d <- d[abs(d$y - cuadro_y[1]) > 2, ]

  anchor_words <- c("INEGI", "Censo", "México", "definitivos", "jidal", "stado", "esultados")
  wm_x <- d$x[d$text %in% anchor_words]
  if (length(wm_x) > 0) d <- d[abs(d$x - wm_x[1]) > 1, ]

  d <- d[!(d$text %in% noise_words), ]
  d <- d[!stri_detect_regex(d$text, "^[\\p{Arabic}]+$"), ]
  d <- d[d$x >= 20, ]
  if (nrow(d) == 0) next

  d <- d[order(d$y, d$x), ]
  d$row_id <- cumsum(c(1, diff(d$y) > 4))

  for (rid in unique(d$row_id)) {
    row <- d[d$row_id == rid, ]
    is_num <- stri_detect_regex(row$text, "^-?[0-9]+$") | row$text == "-"
    name <- paste(row$text[!is_num], collapse = " ")
    if (toupper(trimws(name)) == "MEXICO") next
    vals <- rep(NA_integer_, 5)
    num_rows <- row[is_num, ]
    if (nrow(num_rows) > 0) {
      col_idx <- as.integer(cut(num_rows$x, breaks = bounds, labels = 1:5, right = TRUE))
      v <- ifelse(num_rows$text == "-", 0L, suppressWarnings(as.integer(num_rows$text)))
      for (k in seq_along(col_idx)) if (!is.na(col_idx[k])) vals[col_idx[k]] <- v[k]
    }
    if (!stri_detect_regex(name, "[[:alpha:]]{3,}")) next
    records[[length(records) + 1]] <- c(name = name, as.list(vals))
  }
}

DataRaw <- do.call(rbind, lapply(records[1:118], function(r) {
  data.frame(parsed_name = r$name,
             nucleos_total = r[[2]], total_organizacion_sectores = r[[3]],
             ejidos_con_sectores = r[[4]], cantidad_sectores_grupos = r[[5]],
             integrantes = r[[6]], stringsAsFactors = FALSE)
}))
for (cl in c("nucleos_total", "total_organizacion_sectores", "ejidos_con_sectores",
             "cantidad_sectores_grupos", "integrantes")) {
  DataRaw[[cl]][is.na(DataRaw[[cl]])] <- 0L
}

canon <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean/CensoEjidal1991-RD-FINAL.xlsx", sheet = "Supp") %>%
  select(municipio, ejidos_comunidades)
stopifnot(nrow(DataRaw) == nrow(canon))
stopifnot(all(DataRaw$nucleos_total == canon$ejidos_comunidades))
stopifnot(all(DataRaw$ejidos_con_sectores <= DataRaw$total_organizacion_sectores))

DataClean <- DataRaw %>%
  mutate(municipio = canon$municipio, .before = 1) %>%
  select(-parsed_name)

write_xlsx(list(DataRaw = DataRaw, DataClean = DataClean),
           path = "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean/Cuadro23A_digitized.xlsx")
