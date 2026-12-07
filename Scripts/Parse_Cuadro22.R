library(pdftools)
library(stringi)
library(readxl)
library(dplyr)
library(writexl)

################################################################################
# Digitize Cuadro 22 ("Ejidos y comunidades agrarias, segun asociacion a
# organizaciones agrarias externas, por municipio") from the 1991 VII Censo
# Ejidal, Estado de Mexico.
#
# This table's text extracts extremely unevenly with pdftools::pdf_text():
# names are garbled by font-substitution (e.g. "ΑΤΙΖΑΡΑΝ" for "ATIZAPAN",
# occasional stray Arabic-script glyphs standing in for a dash), rows wrap
# across a variable number of physical lines, and a rotated page-margin
# watermark ("INEGI...1991...Resultados definitivos") gets interleaved into
# the data stream. None of that is reliable to parse from the linearized
# text alone - a value can end up several lines away from its row, or a
# name can render strictly after its own numbers.
#
# Instead this uses pdftools::pdf_data(), which gives each word's real (x, y)
# page coordinates. Words are grouped into rows by y (same physical row on
# the page), and numbers are assigned to columns by x position relative to
# the header's own column anchors (not by left-to-right order), since a
# zero value in a middle column can be rendered as a blank cell with
# nothing printed - no dash, nothing to count - while a later column still
# has a value (confirmed e.g. for ACAMBAY, where the ARIC column is blank
# because ARIC membership is 0, but the final column still reads 11).
#
# Validation: this table's first column (ejidos y comunidades agrarias) is
# already known for this exact 1991 census from CensoEjidal1991-RD-FINAL,
# so every row's first parsed value is checked against it before trusting
# the rest of that row, and the identity total = asociados + no_asociados
# is checked for every row as a second, independent confirmation that the
# column assignment (not just the row order) is correct.
################################################################################

path <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Original/Estado de México.Resultados definitivos.VII Censo Ejidal-Cuadro22.pdf"
pages_data <- pdf_data(path)

# Words that are part of the table's own headers/titles, not data, and the
# watermark fragments pdftools sometimes splits into separate "words"
noise_words <- c(
  "Ejidos", "y", "comunidades", "agrarias,", "agrarias", "según", "asociación",
  "a", "organizaciones", "externas,", "por", "municipio", "Continúa",
  "Continuación", "Conclusión", "ASOCIADOS", "A", "ORGANIZACIONES", "AGRARIAS",
  "MUNICIPΙΟ", "EJIDOS", "Y", "NO", "COMUNIDADES", "TIPO", "ORGANIZACION",
  "TOTAL", "ESTE", "UNION", "ASOCIACION", "RURAL", "INTERES",
  "INEGI", "Censo", "México", "definitivos", "II", "jidal", "stado",
  "1991", "Resultados", "VII", "Ejidal.", "Estado", ",", ".",
  "de", "sultados", "esultados", "994", "E", "r", ":V", ".:Vr", "Vr"
)
# "DE" (uppercase) is deliberately NOT in this list: it is both a header
# word (TIPO DE ORGANIZACION) and part of many real municipio names (VALLE
# DE BRAVO). A stray header "DE" with no name and no numbers is dropped
# later by the "no name, no numbers" row check instead.

# Column header anchors shift a few points page to page, so bounds are
# computed separately from each page's own header words.
# col1=n_nuc, col2=total, col3=union_de_ejidos, col4=aric, col5=no_asociados
get_bounds <- function(hdr) {
  col_x <- c(
    c1 = max(hdr$x[hdr$text == "AGRARIAS"][which.max(hdr$y[hdr$text == "AGRARIAS"])]),
    c2 = hdr$x[hdr$text == "TOTAL"][1],
    c3 = hdr$x[hdr$text == "UNION"][1],
    c4 = hdr$x[hdr$text == "ASOCIACION"][1],
    c5 = hdr$x[hdr$text == "NO"][1]
  )
  c(0, (col_x[-5] + col_x[-1]) / 2, Inf)
}

records <- list()
for (pg in seq_along(pages_data)) {
  d <- pages_data[[pg]]
  bounds <- get_bounds(d)

  # Drop the "CUADRO 22" title row by position - its page number would
  # otherwise collide with a legitimate data value of the same magnitude
  cuadro_y <- d$y[d$text == "CUADRO"]
  if (length(cuadro_y) > 0) d <- d[abs(d$y - cuadro_y[1]) > 2, ]

  # The rotated watermark renders as one word per text line stacked at a
  # single fixed x in the page margin; anchor on any unambiguous watermark
  # word still present and drop every word sharing that x - this catches
  # fragments not individually named above (stray "V", "r", ":", lone
  # digits from "1991")
  anchor_words <- c("INEGI", "Censo", "México", "definitivos", "jidal", "stado", "esultados")
  wm_x <- d$x[d$text %in% anchor_words]
  if (length(wm_x) > 0) d <- d[abs(d$x - wm_x[1]) > 1, ]

  d <- d[!(d$text %in% noise_words), ]
  d <- d[!stri_detect_regex(d$text, "ARIC|COLECTIVO"), ]      # "(ARIC"/"ARIC)" split differently per page
  d <- d[!stri_detect_regex(d$text, "^[\\p{Arabic}]+$"), ]    # stray mis-mapped dash glyphs
  d <- d[d$x >= 20, ]                                          # the left-margin watermark sits at x ~ 11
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
    # a row with no identifiable name (e.g. a lone page-footer number) is
    # never a real data row under y-coordinate-based row reconstruction
    if (!stri_detect_regex(name, "[[:alpha:]]{3,}")) next
    records[[length(records) + 1]] <- c(name = name, as.list(vals))
  }
}

DataRaw <- do.call(rbind, lapply(records[1:118], function(r) {
  data.frame(parsed_name = r$name,
             nucleos_total = r[[2]], asociados_total = r[[3]],
             union_de_ejidos = r[[4]], aric = r[[5]], no_asociados = r[[6]],
             stringsAsFactors = FALSE)
}))
for (cl in c("nucleos_total", "asociados_total", "union_de_ejidos", "aric", "no_asociados")) {
  DataRaw[[cl]][is.na(DataRaw[[cl]])] <- 0L
}

# Validate against the already-digitized 1991 ejidos count for this exact
# census (CensoEjidal1991-RD-FINAL), and the total = asociados + no_asociados
# identity, before trusting the parse
canon <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean/CensoEjidal1991-RD-FINAL.xlsx", sheet = "Supp") %>%
  select(municipio, ejidos_comunidades)
stopifnot(nrow(DataRaw) == nrow(canon))
stopifnot(all(DataRaw$nucleos_total == canon$ejidos_comunidades))
stopifnot(all(DataRaw$asociados_total + DataRaw$no_asociados == DataRaw$nucleos_total))

# Municipio names: use the already-validated canonical 1991 name list
# (same row order, confirmed by the checksum above) rather than this
# table's own garbled text
DataClean <- DataRaw %>%
  mutate(municipio = canon$municipio, .before = 1) %>%
  select(-parsed_name)

write_xlsx(list(DataRaw = DataRaw, DataClean = DataClean),
           path = "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean/Cuadro22_digitized.xlsx")
