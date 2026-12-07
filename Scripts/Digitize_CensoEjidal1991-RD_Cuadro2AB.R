# ---------------------------------------------------------------
# CUADRO 2A / 2B: ejidos y comunidades agrarias con superficie de
# labor, por disponibilidad de riego, por municipio.
# Scanned INEGI PDFs (OCR text layer) -> one Excel file, using word
# positions (same approach as Cuadro1A/1B).
# ---------------------------------------------------------------
library(pdftools)
library(dplyr)
library(stringr)
library(stringi)
library(tibble)
library(writexl)
library(purrr)

# ---- 1. SETTINGS -----------------------------------------------
base_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal1991_RD"
pdf_2A   <- file.path(base_dir, "Original/Estado de México.Resultados definitivos.VII Censo Ejidal-Cuadro2A.pdf")
pdf_2B   <- file.path(base_dir, "Original/Estado de México.Resultados definitivos.VII Censo Ejidal-Cuadro2B.pdf")
out_file <- file.path(base_dir, "Clean/Cuadro2AB_digitized.xlsx")

# Cuadro 2A: EJIDOS Y COMUNIDADES AGRARIAS (con superficie de labor) | SUPERFICIE DE LABOR |
#            SOLO RIEGO (numero, superficie) | SOLO TEMPORAL (numero, superficie)
cols_2A <- c("ejidos_con_labor", "superficie_labor_ha", "riego_n", "riego_ha", "temporal_n", "temporal_ha")
# Cuadro 2B: RIEGO Y TEMPORAL - TOTAL (numero, superficie) | RIEGO superficie | TEMPORAL superficie
cols_2B <- c("riego_temporal_n", "riego_temporal_total_ha", "riego_temporal_riego_ha", "riego_temporal_temporal_ha")

row_tol  <- 5     # pts: words closer vertically are on the same line
join_gap <- 12    # pts: digit groups closer than this are ONE number ("1 238")
col_gap  <- 25    # pts: right edges farther apart than this are different columns

# ---- 2. OCR confusable-character fix ----------------------------
# These INEGI scans OCR some capital letters as visually-identical
# Greek/Cyrillic letters (e.g. Cyrillic "Р" instead of Latin "P" in
# "JILOTEPЕС"). Map every confusable seen (plus the obvious others
# in the same alphabets) back to Latin before any other cleanup.
confusable_from <- paste0(
  "ΑΒΕΖΗΙΚΜΝΟΡΤΥΧ", # Greek caps
  "АВЕКМНОРСТУХ"               # Cyrillic caps
)
confusable_to <- paste0(
  "ABEZHIKMNOPTYX",
  "ABEKMHOPCTYX"
)
fix_confusables <- function(x) chartr(confusable_from, confusable_to, x)

clean_name <- function(x) {
  x |>
    fix_confusables() |>
    stri_trans_general("Latin-ASCII") |>
    str_to_upper() |>
    str_replace_all("[^A-Z ]", " ") |>
    str_squish()
}

# ---- 3. Parser (generic: name column + numeric columns) ---------
parse_pdf <- function(pdf_file, cols) {
  pd <- pdf_data(pdf_file)
  bind_rows(Map(function(w, page) {
    w <- w |>
      filter(!(width == 4 & (x < 15 | x > 760))) |>
      # Drop the rotated-stamp watermark: it falls on whichever page
      # margin is free (left, x~10-11, or right, x~769-770), its
      # glyphs are always exactly 4pt wide, and the real table - name
      # column included - never reaches past x~752/before x~22
      mutate(text = str_trim(text), y_mid = y + height / 2) |>
      filter(text != "") |>
      mutate(
        text_fixed = fix_confusables(text),
        is_num  = str_detect(text, "^[0-9]+([.,][0-9]+)?$|^[-–—]$"),
        is_name = !is_num & text_fixed == str_to_upper(text_fixed) &
          str_detect(text_fixed, "[A-Za-z]"),
        text_n  = clean_name(text)
      ) |>
      arrange(y_mid)

    line <- integer(nrow(w)); cur <- 1L; ys <- w$y_mid[1]
    for (i in seq_len(nrow(w))) {
      if (i > 1 && w$y_mid[i] - mean(ys) > row_tol) { cur <- cur + 1L; ys <- numeric(0) }
      ys <- c(ys, w$y_mid[i]); line[i] <- cur
    }
    w$line <- line

    lines <- lapply(split(w, w$line), function(g) {
      g    <- arrange(g, x)
      name <- paste(g$text_n[g$is_name & !g$text_n %in% c("INEGI", "MUNICIPIO", "CUADRO")], collapse = " ")
      n    <- g[g$is_num, ]
      if (nrow(n) < 1 || !str_detect(name, "^[A-Z ]{3,}$")) return(NULL)
      grp  <- cumsum(c(TRUE, (n$x[-1] - (n$x + n$width)[-nrow(n)]) > join_gap))
      list(name = name,
           vals = n |> mutate(grp = grp) |> group_by(grp) |>
             summarise(txt = paste(text, collapse = ""),
                       x_right = max(x + width), .groups = "drop"))
    })
    keep <- Filter(Negate(is.null), lines)
    if (length(keep) == 0) return(NULL)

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
      tibble(page = page, municipio_raw = l$name) |> bind_cols(set_names(as.list(row), cols))
    }))
  }, pd, seq_along(pd)))
}

# ---- 4. Run on both cuadros --------------------------------------
tabA <- parse_pdf(pdf_2A, cols_2A)
tabB <- parse_pdf(pdf_2B, cols_2B)

# ---- 5. Normalize municipio names to the canonical list ----------
# Canonical names come from Cuadro1A's own digitization (same census,
# same municipio set), so OCR quirks here can be matched against a
# list that's already been validated.
library(readxl)
canon <- read_excel(file.path(base_dir, "Clean/CensoEjidal1991-RD-Cuadro1A.xlsx"), sheet = "DataClean") |>
  pull(municipio) |> unique()

match_canon <- function(df) {
  df <- df |> mutate(municipio = clean_name(municipio_raw))
  # drop the state-total row ("MEXICO")
  df <- df |> filter(municipio != "MEXICO")
  dist <- adist(df$municipio, canon)
  best <- apply(dist, 1, which.min)
  df$municipio_match <- canon[best]
  df$match_dist <- apply(dist, 1, min)
  df
}

tabA <- match_canon(tabA)
tabB <- match_canon(tabB)

cat("Cuadro2A:", nrow(tabA), "rows;", sum(tabA$match_dist > 0), "non-exact name matches\n")
if (any(tabA$match_dist > 0)) print(tabA |> filter(match_dist > 0) |> select(municipio_raw, municipio_match, match_dist))
cat("Cuadro2B:", nrow(tabB), "rows;", sum(tabB$match_dist > 0), "non-exact name matches\n")
if (any(tabB$match_dist > 0)) print(tabB |> filter(match_dist > 0) |> select(municipio_raw, municipio_match, match_dist))

# Rename to the matched canonical municipio, drop the helper columns
tabA_clean <- tabA |> transmute(page, municipio = municipio_match, !!!cols_2A |> set_names() |> map(~sym(.x)))
tabB_clean <- tabB |> transmute(page, municipio = municipio_match, !!!cols_2B |> set_names() |> map(~sym(.x)))

# ---- 6. Combine 2A + 2B, with arithmetic consistency checks ------
combined <- full_join(tabA_clean |> rename(page_A = page),
                       tabB_clean |> rename(page_B = page),
                       by = "municipio") |>
  mutate(
    revisar_count = as.integer(abs(
      coalesce(riego_n, 0) + coalesce(temporal_n, 0) + coalesce(riego_temporal_n, 0) -
        coalesce(ejidos_con_labor, 0)
    ) > 0),
    revisar_area = as.integer(abs(
      coalesce(riego_ha, 0) + coalesce(temporal_ha, 0) + coalesce(riego_temporal_total_ha, 0) -
        coalesce(superficie_labor_ha, 0)
    ) > 0.5),
    revisar_2B_split = as.integer(abs(
      coalesce(riego_temporal_riego_ha, 0) + coalesce(riego_temporal_temporal_ha, 0) -
        coalesce(riego_temporal_total_ha, 0)
    ) > 0.5)
  )

cat("\nCombined:", nrow(combined), "rows;",
    sum(combined$revisar_count), "count mismatches,",
    sum(combined$revisar_area), "area mismatches,",
    sum(combined$revisar_2B_split), "2B split mismatches\n")
missing <- setdiff(canon, combined$municipio)
if (length(missing) > 0) cat("Canonical municipios missing from the combined table:", paste(missing, collapse = ", "), "\n")

# ---- 7. Write a single Excel file with both cuadros --------------
write_xlsx(
  list(Cuadro2A_Raw = tabA, Cuadro2B_Raw = tabB, Combined = combined),
  path = out_file
)
cat("\nSaved:", out_file, "\n")
