library(pdftools)
library(stringi)
library(readxl)
library(dplyr)
library(writexl)

################################################################################
# Digitize Cuadro 23B ("Ejidos y comunidades agrarias, segun tipo de
# organizacion interna de los ejidatarios o comuneros, por municipio" - the
# "para explotacion de unidades economicas no agropecuarias ni forestales"
# half of the internal-organization table) from the 1991 VII Censo Ejidal,
# Estado de Mexico.
#
# Same approach as parse_Cuadro22.R / parse_Cuadro23A.R: pdftools::pdf_data()
# gives each word's real page (x, y) coordinates, grouped into rows by y and
# assigned to columns by x position relative to the page's own header
# anchors (a value can be rendered with nothing printed, no dash, when it
# is 0, so left-to-right token order alone would misassign a later
# column's value into an earlier, actually-empty one).
#
# Unlike Cuadro 22/23A, this table has no "ejidos y comunidades agrarias"
# grand-total column of its own, so it cannot be checked against
# CensoEjidal1991-RD-FINAL's ejidos_comunidades directly. Instead, since
# "con este tipo de organizacion" (c1) and "sin este tipo" (c3) describe the
# same municipio from opposite sides, c1 + c3 should never exceed the known
# total nucleos (it legitimately falls short for municipios where some
# nucleos' status on this specific variable was not specified in the
# original census, which the table's own total/breakdown columns elsewhere
# also don't fully reconcile against "sin especificar" rows - see e.g.
# Cuadro22, where union + aric does not partition the total either). One
# row (Temascaltepec) is split across an unusually tall physical row that
# the normal row grouping does not fully capture, so unclaimed numeric
# tokens for a name that captured none are "rescued" to the nearest name
# by y-distance as a second pass.
################################################################################

path <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Original/Estado de México.Resultados definitivos.VII Censo Ejidal-Cuadro23B.pdf"
pages_data <- pdf_data(path)

noise_words <- c(
  "Ejidos", "y", "comunidades", "agrarias", ",", "según", "tipo", "de",
  "organización", "interna", "los", "ejidatarios", "o", "comuneros", "comuneros,", "por",
  "municipio", "Continúa", "Continuación", "Conclusión",
  "MUNICIPΙΟ", "CON", "ORGANIZACION", "AGRARIA", "INTERNA", "TIPO", "DE",
  "SIN", "ESTE", "PARA", "EXPLOTACION", "UNIDADES", "ECONOMICAS", "NO",
  "AGROPECUARIAS", "NI", "FORESTALES", "EJIDOS", "Y", "COMUNIDADES", "AGRARIAS",
  "INEGI", "Censo", "México", "definitivos", "II", "jidal", "stado",
  "1991", "Resultados", "VII", "Ejidal.", "Estado", ".",
  "sultados", "esultados", "994", "E", "r", "V", ":", ".:Vr", "Vr", "destado"
)

get_bounds <- function(hdr) {
  # col1/col2's own header words sit in a narrow y-band; restricting to it
  # avoids picking up the same words from the type-description text above
  narrow <- hdr[hdr$y >= 175 & hdr$y <= 225, ]
  c1 <- min(narrow$x[narrow$text == "EJIDOS"])
  u_x <- narrow$x[narrow$text == "UNIDADES"]
  c2 <- min(u_x[u_x > c1])
  c3 <- min(hdr$x[hdr$text == "SIN"])
  col_x <- c(c1, c2, c3)
  c(0, (col_x[-3] + col_x[-1]) / 2, Inf)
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
  is_num_all <- stri_detect_regex(d$text, "^-?[0-9]+$") | d$text == "-"

  page_records <- list()
  for (rid in unique(d$row_id)) {
    row <- d[d$row_id == rid, ]
    is_num <- stri_detect_regex(row$text, "^-?[0-9]+$") | row$text == "-"
    name <- paste(row$text[!is_num], collapse = " ")
    if (toupper(trimws(name)) == "MEXICO") next
    if (!stri_detect_regex(name, "[[:alpha:]]{3,}")) next
    page_records[[length(page_records) + 1]] <- list(
      name = name, nums = row[is_num, ], y = mean(row$y[!is_num])
    )
  }

  # Rescue pass: a name whose own cluster captured no numbers at all (an
  # unusually tall row pulled its values further away than the normal
  # grouping distance) claims the nearest still-unclaimed numeric tokens
  claimed <- unlist(lapply(page_records, function(r) if (nrow(r$nums) > 0) rownames(r$nums)))
  for (i in seq_along(page_records)) {
    if (nrow(page_records[[i]]$nums) == 0) {
      pool <- d[is_num_all & !(rownames(d) %in% claimed), ]
      if (nrow(pool) > 0) {
        near <- pool[order(abs(pool$y - page_records[[i]]$y))[1:min(3, nrow(pool))], ]
        page_records[[i]]$nums <- near
        claimed <- c(claimed, rownames(near))
      }
    }
  }

  for (r in page_records) {
    vals <- rep(NA_integer_, 3)
    if (nrow(r$nums) > 0) {
      col_idx <- as.integer(cut(r$nums$x, breaks = bounds, labels = 1:3, right = TRUE))
      v <- ifelse(r$nums$text == "-", 0L, suppressWarnings(as.integer(r$nums$text)))
      for (k in seq_along(col_idx)) if (!is.na(col_idx[k])) vals[col_idx[k]] <- v[k]
    }
    records[[length(records) + 1]] <- c(name = r$name, as.list(vals))
  }
}

DataRaw <- do.call(rbind, lapply(records[1:118], function(r) {
  data.frame(parsed_name = r$name, ejidos_con_tipo = r[[2]],
             unidades_economicas = r[[3]], sin_este_tipo = r[[4]],
             stringsAsFactors = FALSE)
}))
for (cl in c("ejidos_con_tipo", "unidades_economicas", "sin_este_tipo")) {
  DataRaw[[cl]][is.na(DataRaw[[cl]])] <- 0L
}

canon <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean/CensoEjidal1991-RD-FINAL.xlsx", sheet = "Supp") %>%
  select(municipio, ejidos_comunidades)
stopifnot(nrow(DataRaw) == nrow(canon))
# ejidos_con_tipo + sin_este_tipo should never exceed the municipio's known
# total nucleos; it may legitimately fall short (see header note above)
gap <- canon$ejidos_comunidades - (DataRaw$ejidos_con_tipo + DataRaw$sin_este_tipo)
stopifnot(all(gap >= 0))
cat("Rows where ejidos_con_tipo + sin_este_tipo falls short of total nucleos:\n")
print(table(cut(gap, c(-1, 0, 2, 5, Inf), labels = c("0", "1-2", "3-5", ">5"))))

DataClean <- DataRaw %>%
  mutate(municipio = canon$municipio, .before = 1) %>%
  select(-parsed_name)

write_xlsx(list(DataRaw = DataRaw, DataClean = DataClean),
           path = "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Clean/Cuadro23B_digitized.xlsx")
