library(tidyverse)
library(janitor)

folder <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal2007/datos/cej_2007_municipal/"
files  <- list.files(folder, pattern = "^ce_2007_\\d+\\.csv$", full.names = TRUE) |> sort()

norm <- function(x) x |> as.character() |> stringi::stri_trans_general("Latin-ASCII") |>
  str_to_lower() |> str_squish()

# One CSV line -> vector of its fields (handles quoted commas)
split_line <- function(x) {
  if (!nzchar(x)) return(character(0))
  unlist(read.csv(text = x, header = FALSE, colClasses = "character",
                  na.strings = character()), use.names = FALSE)
}

describe_file <- function(path) {
  raw  <- read_lines(path, n_max = 200) |> str_remove("^\ufeff")
  col1 <- map_chr(raw, ~ norm(first(c(split_line(.x), ""))))
  h    <- which(str_detect(col1, "^entidad_federativa\\s*_y_municipio$"))[1]
  if (is.na(h)) return(tibble(file = basename(path), column = "HEADER NOT FOUND"))
  
  pre    <- raw[seq_len(h - 1)] |> map(split_line) |> unlist() |> str_squish()
  pre    <- pre[pre != ""]
  is_num <- str_detect(pre, "(?i)^cuadro\\s*\\d+$")
  hdr    <- str_squish(split_line(raw[h]))
  
  tibble(
    file         = basename(path),
    cuadro       = first(pre[is_num]),
    title        = pre[!is_num & !str_starts(pre, "INEGI")] |> paste(collapse = " ") |>
      str_remove(" por entidad federativa y municipio$"),
    position     = seq_along(hdr),
    column       = hdr,                         # heading as written in the file
    column_clean = make_clean_names(hdr)        # name it will have in R
  )
}

dictionary <- map_dfr(files, describe_file)

# 1) One line per file: which table is it?
dictionary |> distinct(file, cuadro, title) |> print(n = Inf, width = Inf)

# 2) Every heading, per file
dictionary |> select(file, position, column_clean) |> print(n = Inf)

# 3) Save a copy to open in Excel (goes to getwd())
write_csv(dictionary, "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal2007/datos/ce_2007_dictionary.csv")