# ---------------------------------------------------------------
# CUADRO 1A: ejidos y superficie por municipio
# Scanned INEGI PDF (OCR text layer) -> Excel, using word positions.
# Install once: install.packages(c("pdftools","dplyr","stringr","stringi","tibble","writexl"))
# ---------------------------------------------------------------
library(pdftools)
library(dplyr)
library(stringr)
library(stringi)
library(tibble)
library(writexl)
library(purrr)

# ---- 1. SETTINGS -----------------------------------------------
pdf_file  <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/Estado de México.Resultados definitivos.VII Censo Ejidal-Cuadro1A.pdf"
out_file  <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD/CensoEjidal1991-RD-Cuadro1A.xlsx"

cols     <- c("ejidos_comunidades", "superficie_total_ha", "parcelada_ha", "no_parcelada_ha")

row_tol  <- 5     # pts: words closer vertically are on the same line
join_gap <- 12    # pts: digit groups closer than this are ONE number ("1 238")
col_gap  <- 25    # pts: right edges farther apart than this are different columns

# ---- 2. Parser (works for any table with a name column + numbers)
parse_page <- function(w, page, cols) {
  w <- w |>
    mutate(text = str_trim(text), y_mid = y + height / 2) |>
    filter(text != "") |>
    mutate(
      is_num   = str_detect(text, "^[0-9]+([.,][0-9]+)?$|^[-–—]$"),
      # names are printed in CAPITALS; the mixed-case INEGI stamp is ignored
      is_name  = !is_num & text == str_to_upper(text) & str_detect(text, "\\p{L}"),
      text_n   = stri_trans_general(text, "Any-Latin; Latin-ASCII") |> str_to_upper()
    ) |>
    arrange(y_mid)
  # group words into lines: compare each word with the line's MEAN height
  # (chaining word-to-word would merge rows through the stacked margin stamp)
  line <- integer(nrow(w)); cur <- 1L; ys <- w$y_mid[1]
  for (i in seq_len(nrow(w))) {
    if (i > 1 && w$y_mid[i] - mean(ys) > row_tol) { cur <- cur + 1L; ys <- numeric(0) }
    ys <- c(ys, w$y_mid[i]); line[i] <- cur
  }
  w$line <- line

  lines <- lapply(split(w, w$line), function(g) {
    g    <- arrange(g, x)
    name <- paste(g$text_n[g$is_name & !g$text_n %in% c("INEGI", "EII")], collapse = " ")
    n    <- g[g$is_num, ]
    if (nrow(n) < 2 || !str_detect(name, "^[A-Z .]{3,}$")) return(NULL)
    grp  <- cumsum(c(TRUE, (n$x[-1] - (n$x + n$width)[-nrow(n)]) > join_gap))
    list(name = name,
         vals = n |> mutate(grp = grp) |> group_by(grp) |>
           summarise(txt = paste(text, collapse = ""),
                     x_right = max(x + width), .groups = "drop"))
  })
  keep <- Filter(Negate(is.null), lines)
  if (length(keep) == 0) return(NULL)

  # column positions: cluster the right edges of all numbers on the page
  xr    <- sort(unlist(lapply(keep, \(l) l$vals$x_right)))
  edges <- as.numeric(tapply(xr, cumsum(c(TRUE, diff(xr) > col_gap)), mean))
  if (length(edges) != length(cols))
    warning("Page ", page, ": found ", length(edges), " columns, expected ",
            length(cols), ". Check col_gap or the column names.", call. = FALSE)

  bind_rows(lapply(keep, function(l) {
    j   <- sapply(l$vals$x_right, \(x) which.min(abs(edges - x)))
    row <- rep(NA_real_, length(cols))
    ok  <- j <= length(cols)
    row[j[ok]] <- suppressWarnings(
      as.numeric(str_replace(l$vals$txt[ok], ",", ".")))     # "-" becomes NA
    tibble(page = page, municipio = l$name) |> bind_cols(set_names(as.list(row), cols))
  }))
}

# ---- 3. Run ------------------------------------------------------
pd  <- pdf_data(pdf_file)
tab <- bind_rows(Map(parse_page, pd, seq_along(pd), MoreArgs = list(cols = cols)))

# ---- 4. Check ----------------------------------------------------
tab <- tab |>
  mutate(revisar = as.integer(
    is.na(superficie_total_ha) | is.na(parcelada_ha) |
      abs(superficie_total_ha - (parcelada_ha + coalesce(no_parcelada_ha, 0))) > 0.01
  ))

cat(nrow(tab), "rows;", sum(tab$revisar), "to review (revisar = 1)\n")
print(tab |> filter(revisar == 1), n = Inf)

# ---- 5. Write Excel ----------------------------------------------
write_xlsx(tab, out_file)
cat("Saved:", out_file, "\n")
