library(tidyverse)
library(janitor)
library(stringr)
library(openxlsx)
library(readxl)

# ==============================================================
# 1. CONFIGURATION
# ==============================================================
folder <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal2007/datos/cej_2007_municipal/"  # folder with the municipal CSVs
f01 <- file.path(folder, "ce_2007_01.csv")   # table (cuadro) 1: ejidos and total area
f37 <- file.path(folder, "ce_2007_37.csv")   # table (cuadro) 37: measured nuclei and dominio pleno

# Municipality names that differ between the two tables 
fixes <- c(
  "solidaridqad"                  = "solidaridad",                   
  "guadalupe de ramirez"          = "guadalupe ramirez",             
  "san juan mixtepec -dto. 26-"   = "san juan mixtepec -distr. 26-", 
  "villa de chilapa de diaz"      = "santa maria chilapa de diaz",  
  'la "pe"'                       = "la pe"
)

# The 32 statesin the order INEGI lists them 
state_names <- c("aguascalientes","baja california","baja california sur","campeche",
                 "coahuila","colima","chiapas","chihuahua","distrito federal","durango","guanajuato",
                 "guerrero","hidalgo","jalisco","mexico","michoacan","morelos","nayarit","nuevo leon",
                 "oaxaca","puebla","queretaro","quintana roo","san luis potosi","sinaloa","sonora",
                 "tabasco","tamaulipas","tlaxcala","veracruz de ignacio de la llave","yucatan","zacatecas")

# Regular expressions that recognize each state's header row 
state_pats <- c("^aguascalientes$","^baja california$","^baja california sur$","^campeche$",
                "^coahuila","^colima$","^chiapas$","^chihuahua$","^(distrito federal|ciudad de mexico)$",
                "^durango$","^guanajuato$","^guerrero$","^hidalgo$","^jalisco$","^(mexico|estado de mexico)$",
                "^michoacan","^morelos$","^nayarit$","^nuevo leon$","^oaxaca$","^puebla$","^queretaro",
                "^quintana roo$","^san luis potosi$","^sinaloa$","^sonora$","^tabasco$","^tamaulipas$",
                "^tlaxcala$","^veracruz de ignacio de la llave$","^yucatan$","^zacatecas$")

# ==============================================================
# 2. TABLE 1 (ejidos and total area)
# ==============================================================

# ---- 2a. Find the header line ----
lines01 <- read_lines(f01, n_max = 200) |>                            # Read first 200 lines of the selected csv 
  str_remove("^﻿")      

col1_01 <- lines01 |>                                                 # Extract and clean the first field of each line 
  str_extract('^("[^"]*"|[^,]*)') |>                                  
  str_remove_all('"') |>                                              
  as.character() |>                                                   
  str_replace_all("µ", "a") |>                                   
  stringi::stri_trans_general("Latin-ASCII") |>                       
  str_to_lower() |>                                                   
  str_squish()                                                        

skip01 <- which(str_detect(col1_01, "^entidad_federativa\\s*_y_municipio$"))[1] - 1   # Obtain the number of title lines above the header
if (is.na(skip01)) stop("Header not found in ce_2007_01.csv")               

# ---- 2b. Read the file skipping the title lines ----
d01 <- suppressWarnings(
  read_csv(f01, skip = skip01, col_types = cols(.default = col_character()),   
           show_col_types = FALSE)) |>
  clean_names() |>                                                    
  rename(place = entidad_federativa_y_municipio)                      

# ---- 2c. Check that the columns we need exist ----
need01 <- c(n_nuc = "ejidos_y_comunidades",                           
            a_tot = "superficie_total_ha")     

falta01 <- setdiff(need01, names(d01))                                
if (length(falta01) > 0) {
  message("Available columns in ce_2007_01.csv:"); print(names(d01))   
  stop("Did not find: ", paste(falta01, collapse = ", "))                 
}

# ---- 2d. Make a clean (normalized) copy of the place name ----
d01 <- d01 |>
  mutate(place_norm = place |>
           as.character() |>
           str_replace_all("µ", "a") |>                          
           stringi::stri_trans_general("Latin-ASCII") |>            
           str_to_lower() |>                                         
           str_squish())                                            

# ---- 2e. Remove footnotes, blank rows and the national total ----
end01 <- which(str_starts(d01$place_norm, "nota"))[1]                 
if (!is.na(end01)) d01 <- d01[seq_len(end01 - 1), ]               
d01 <- d01 |> filter(!is.na(place), place_norm != "estados unidos mexicanos")   # Drop blank rows and the national row

# ---- 2f. Assign each row to its state ----
p <- d01$place_norm
k <- rep(NA_integer_, length(p))

for (j in seq_along(state_pats)) k[str_detect(p, state_pats[j])] <- j # Identify potential state header rows using regular expressions.
cand <- which(!is.na(k))
if (length(cand) == 0) stop("ce_2007_01.csv: could not find state rows")

# Numeric size of each row (NA -> -1), used to break ties in favor of the real state header (see chunk one).
v <- replace_na(suppressWarnings(as.numeric(str_remove_all(d01$ejidos_y_comunidades, "[,\\s]"))), -1)

len <- integer(length(cand))                                          # Some municipality names match state names. Thus, identify the most likely state headers by finding the longest sequence of candidate rows whose state indices are strictly increasing.
prev <- rep(NA_integer_, length(cand))

for (a in seq_along(cand)) {
  ok <- which(seq_along(cand) < a & k[cand] < k[cand[a]])              # Find earlier candidates with smaller state indices
  if (length(ok) == 0) { len[a] <- 1L; next }
  o <- ok[order(-len[ok], k[cand[ok]], -v[cand[ok]], cand[ok])][1]     # CHANGED: ties are now broken by the larger row total (-v) before the row position
  len[a] <- len[o] + 1L; prev[a] <- o
}

a <- order(-len, k[cand], -v[cand], cand)[1]                           # CHANGED: Find the candidate that ends the longest chain (ties broken by larger row total)
chain <- integer(0)
while (!is.na(a)) { chain <- c(a, chain); a <- prev[a] }
state_rows <- cand[chain]                                             # Get row numbers of the most likely state header rows

absent <- setdiff(state_names, state_names[k[state_rows]])             # Identify states with no header row in this file
if (length(absent) > 0) message("States with no rows in ce_2007_01.csv:", paste(absent, collapse = ", "))

idx <- findInterval(seq_along(p), state_rows)

d01 <- d01 |>
  mutate(state = c(NA, state_names[k[state_rows]])[idx + 1],           # Assign each row to its corresponding state (NA before the first state header)
         level = if_else(seq_along(p) %in% state_rows, "state", "municipality")) # Label state headers as "state" and all other rows as "municipality"

# ---- 2g. Keep municipalities, build the join key, convert to numbers ----
t01 <- d01 |>
  filter(level == "municipality", !is.na(state)) |>                   # Keep only municipality rows that belong to a state
  mutate(muni = ifelse(place_norm %in% names(fixes), fixes[place_norm], place_norm),   # Apply spelling fixes
         key = paste(state, muni, sep = "|")) |>                      
  select(key, state, muni, place, all_of(need01)) |>                  # Keep ID columns plus the needed ones
  mutate(across(all_of(names(need01)),
                ~ suppressWarnings(as.numeric(str_remove_all(.x, "[,\\s]")))))   # Text to number. "C" or "-" become NA

# ---- 2h. Handle repeated keys ----
dup <- duplicated(t01$key)                                      
if (any(dup)) {
  warning("ce_2007_01.csv: ", sum(dup), " repeated keys; the first one is conserved: ",
          paste(unique(t01$key[dup]), collapse = "; "))               
  t01 <- t01[!dup, ]                                          
}

t01 <- t01 |> mutate(in_01 = TRUE)

# ==============================================================
# 3. TABLE 37 (measured nuclei and dominio pleno) (SAME STEPS)
# ==============================================================

# ---- 3a. Find the header line ----
lines37 <- read_lines(f37, n_max = 200) |>                            # Read first 200 lines of the selected csv 
  str_remove("^﻿")

col1_37 <- lines37 |>                                                 # Extract and clean the first field of each line 
  str_extract('^("[^"]*"|[^,]*)') |>                                  
  str_remove_all('"') |>                                              
  as.character() |>
  str_replace_all("µ", "a") |>                                   
  stringi::stri_trans_general("Latin-ASCII") |>                      
  str_to_lower() |>                                                  
  str_squish()                                                       

skip37 <- which(str_detect(col1_37, "^entidad_federativa\\s*_y_municipio$"))[1] - 1   # Obtain the number of title lines above the header
if (is.na(skip37)) stop("Header not found in ce_2007_37.csv")                

# ---- 3b. Read the file with every column as text ----
d37 <- suppressWarnings(
  read_csv(f37, skip = skip37, col_types = cols(.default = col_character()),
           show_col_types = FALSE)) |>
  clean_names() |>                                                    
  rename(place = entidad_federativa_y_municipio)                    

# ---- 3c. Check that the columns we need exist ----
need37 <- c(n_meas = "ejidos_y_comunidades_medidos",                                   # Nuclei measured under PROCEDE
            n_dp   = "ejidos_y_comunidades_que_optaron_por_el_dominio_pleno_total",    # Nuclei that adopted dominio pleno
            a_dp   = "superficie_en_dominio_pleno_ha")                                 # Area in dominio pleno (ha)

falta37 <- setdiff(need37, names(d37))                                # Flag missing columns, if any
if (length(falta37) > 0) {
  message("Available columns in ce_2007_37.csv:"); print(names(d37))
  stop("Did not find: ", paste(falta37, collapse = ", "))
}

# ---- 3d. Add a clean (normalized) copy of the place name ----
d37 <- d37 |>
  mutate(place_norm = place |>
           as.character() |>
           str_replace_all("µ", "a") |>
           stringi::stri_trans_general("Latin-ASCII") |>
           str_to_lower() |>
           str_squish())

# ---- 3e. Remove footnotes, blank rows and the national total ----
end37 <- which(str_starts(d37$place_norm, "nota"))[1]                 
if (!is.na(end37)) d37 <- d37[seq_len(end37 - 1), ]                   
d37 <- d37 |> filter(!is.na(place), place_norm != "estados unidos mexicanos") # Drop blank rows and the national row

# ---- 3f. Assign each row to its state ----
p <- d37$place_norm
k <- rep(NA_integer_, length(p))

for (j in seq_along(state_pats)) k[str_detect(p, state_pats[j])] <- j # Identify potential state header rows using regular expressions.
cand <- which(!is.na(k))
if (length(cand) == 0) stop("ce_2007_37.csv: did not find state rows")

# Numeric size of each row (NA -> -1). A state header's total is larger than any single municipality, so it is used to break ties between a real header and a municipality with the same name (e.g., "Morelos" in Michoacán).
v <- replace_na(suppressWarnings(as.numeric(str_remove_all(d37$ejidos_y_comunidades_medidos, "[,\\s]"))), -1)

len <- integer(length(cand))                                          # Some municipality names match state names. Thus, identify the most likely state headers by finding the longest sequence of candidate rows whose state indices are strictly increasing.
prev <- rep(NA_integer_, length(cand))

for (a in seq_along(cand)) {
  ok <- which(seq_along(cand) < a & k[cand] < k[cand[a]])              # Find earlier candidates with smaller state indices
  if (length(ok) == 0) { len[a] <- 1L; next }
  o <- ok[order(-len[ok], k[cand[ok]], -v[cand[ok]], cand[ok])][1]     # CHANGED: ties are now broken by the larger row total (-v) before the row position
  len[a] <- len[o] + 1L; prev[a] <- o
}

a <- order(-len, k[cand], -v[cand], cand)[1]                           # CHANGED: Find the candidate that ends the longest chain (ties broken by larger row total)
chain <- integer(0)
while (!is.na(a)) { chain <- c(a, chain); a <- prev[a] }
state_rows <- cand[chain]                                             # Get row numbers of the most likely state header rows

absent <- setdiff(state_names, state_names[k[state_rows]])             # Identify states with no header row in this file
if (length(absent) > 0) message("States with no rows in ce_2007_37.csv:", paste(absent, collapse = ", "))

idx <- findInterval(seq_along(p), state_rows)

d37 <- d37 |>
  mutate(state = c(NA, state_names[k[state_rows]])[idx + 1],           # Assign each row to its corresponding state (NA before the first state header)
         level = if_else(seq_along(p) %in% state_rows, "state", "municipality")) # Label state headers as "state" and all other rows as "municipality"

# ---- 3g. Keep municipalities, build the join key, convert to numbers ----
t37 <- d37 |>
  filter(level == "municipality", !is.na(state)) |>                   # Keep only municipality rows that belong to a state
  mutate(muni = ifelse(place_norm %in% names(fixes), fixes[place_norm], place_norm),   # Apply spelling fixes
         key = paste(state, muni, sep = "|")) |>
  select(key, state, muni, place, all_of(need37)) |>
  mutate(across(all_of(names(need37)),
                ~ suppressWarnings(as.numeric(str_remove_all(.x, "[,\\s]")))))   # Text to number. "C" or "-" become NA

# ---- 3h. Handle repeated keys ----
dup <- duplicated(t37$key)

if (any(dup)) {
  warning("ce_2007_37.csv: ", sum(dup), " repeated keys; the first one is conserved: ",
          paste(unique(t37$key[dup]), collapse = "; "))
  t37 <- t37[!dup, ]
}

t37 <- t37 |> mutate(in_37 = TRUE)

# ==============================================================
# 4. JOIN THE TWO TABLES AND BUILD THE OUTCOMES
# ==============================================================
no_match <- anti_join(t37, t01, by = "key") # Municipalities of table 37 with no match in table 1                  

if (nrow(no_match) > 0) {
  message("\nMunicipalities in table 37 without a match in table 1:")
  print(select(no_match, state, place), n = Inf)                   
}

no_match <- anti_join(t01, t37, by = "key") # Municipalities of table 1 with no match in table 37                     

if (nrow(no_match) > 0) {
  message("\nMunicipalities in table 37 without a match in table 1:")
  print(select(no_match, state, place), n = Inf)                   
}

d2 <- t01 |>
  left_join(select(t37, key, n_meas, n_dp, a_dp, in_37), by = "key") |>
  mutate(in_37         = as.numeric(replace_na(in_37, FALSE)),
         in_01         = as.numeric(replace_na(in_01, FALSE)))

# ==============================================================
# 4b. FILL MISSING n_nuc FOR EDOMEX FROM THE DIGITIZED CUADRO 2.1.1
# ==============================================================
# n_nuc (ejidos_y_comunidades) is missing for some Edomex municipalities in
# ce_2007_01.csv (e.g. Valle de Chalco Solidaridad). Cuadro 2.1.1 ("Nucleos
# agrarios ... por municipio") reports the same count independently; use it
# to fill only the missing cells, never to overwrite an existing value, and
# only for state == "mexico" since that table only covers Edomex.
nucleos21 <- read_excel(
  "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal2007/TabuladosBasicos/NucleosAgrarios_Cuadro2.1.1_digitized.xlsx",
  sheet = "DataClean"
) |>
  # Match ce_2007_01.csv's spelling for these two municipalities
  mutate(municipio = recode_values(municipio,
                                    from = c("coacalco", "mexicaltzingo de iturbide"),
                                    to = c("coacalco de berriozabal", "mexicaltzingo"),
                                    default = municipio)) |>
  select(muni = municipio, n_nuc_cuadro21 = nucleos_total)

d2 <- d2 |>
  left_join(nucleos21, by = "muni") |>
  mutate(n_nuc = if_else(state == "mexico" & is.na(n_nuc), n_nuc_cuadro21, n_nuc)) |>
  select(-n_nuc_cuadro21)

# For any Edomex municipality still missing n_nuc (currently just Valle de
# Chalco Solidaridad, absent from Cuadro 2.1.1 too), n_meas/n_dp from table
# 37 are themselves a lower bound on n_nuc - a nucleus can't be measured or
# have adopted dominio pleno without existing. Impute with that lower bound
# rather than leaving a known-nonzero count as NA.
d2 <- d2 |>
  mutate(n_nuc = if_else(state == "mexico" & is.na(n_nuc),
                          pmax(n_meas, n_dp, na.rm = TRUE), n_nuc))

# ==============================================================
# 4c. FOLD POST-1990 SPLIT MUNICIPALITIES BACK INTO THEIR ORIGIN, BEFORE ANY
#     RATIO IS CALCULATED
# ==============================================================
# Valle de Chalco Solidaridad, Luvianos and San Jose del Rincon were all
# created after 1990, largely out of Chalco, Tejupilco and San Felipe del
# Progreso respectively. Add each child's counts into its origin
# municipality's row so the combined row reflects the pre-split boundary;
# NA + a known value is treated as the known value (not NA), since a
# missing count should not erase an otherwise-known one.
fold_into_parent <- function(df, child, parent) {
  child_row  <- df[df$state == "mexico" & df$muni == child, ]
  parent_idx <- which(df$state == "mexico" & df$muni == parent)
  if (nrow(child_row) == 0 || length(parent_idx) == 0) return(df)

  sum_or_na <- function(a, b) if (all(is.na(c(a, b)))) NA_real_ else sum(c(a, b), na.rm = TRUE)

  df$n_nuc[parent_idx]  <- sum_or_na(df$n_nuc[parent_idx],  child_row$n_nuc)
  df$a_tot[parent_idx]  <- sum_or_na(df$a_tot[parent_idx],  child_row$a_tot)
  df$n_meas[parent_idx] <- sum_or_na(df$n_meas[parent_idx], child_row$n_meas)
  df$n_dp[parent_idx]   <- sum_or_na(df$n_dp[parent_idx],   child_row$n_dp)
  df$a_dp[parent_idx]   <- sum_or_na(df$a_dp[parent_idx],   child_row$a_dp)
  df$in_01[parent_idx]  <- max(df$in_01[parent_idx], child_row$in_01)
  df$in_37[parent_idx]  <- max(df$in_37[parent_idx], child_row$in_37)
  df
}

d2 <- d2 |> fold_into_parent("valle de chalco solidaridad", "chalco")
d2 <- d2 |> fold_into_parent("luvianos", "tejupilco")
d2 <- d2 |> fold_into_parent("san jose del rincon", "san felipe del progreso")

# ==============================================================
# 4d. CALCULATE THE RATIOS
# ==============================================================
d2 <- d2 |>
  mutate(dp_rate       = if_else(n_meas > 0, n_dp / n_meas, NA_real_),
         dp_area_share = if_else(a_tot  > 0, a_dp / a_tot,  NA_real_))

# ==============================================================
# 5. EXPLORATORY STATISTICS (municipalities only)
# ==============================================================
cat("\nTotal number of municipalities in the combined df:", nrow(d2), "\n")            
cat("  with data in table 37:", sum(d2$in_37), "\n")             
cat("  without measured ejidos (absent from table 37):", sum(!d2$in_37), "\n\n")

print(summary(d2[c("n_nuc", "a_tot", "n_meas", "n_dp", "a_dp", "dp_rate", "dp_area_share")]))   

x <- d2$dp_rate[is.finite(d2$dp_rate)]                                
cat("\nSkewness of the adoption rate:", round(mean((x - mean(x))^3) / sd(x)^3, 2), "\n")   

x <- d2$dp_area_share[is.finite(d2$dp_area_share)]                    
cat("Skewness of the area share:", round(mean((x - mean(x))^3) / sd(x)^3, 2), "\n")

print(quantile(d2$dp_rate, seq(0, 1, 0.1), na.rm = TRUE))             # Deciles of the adoption rate

n_dp_todos <- replace_na(d2$n_dp, 0)                                  # No measured nuclei = 0 cases
cat("\nProportion of municipalities with at least one adopter between municipalities with measured ejidos:",
    round(mean(d2$n_dp > 0, na.rm = TRUE), 3), "\n")                  
cat("Proportion of municipalities with at least one adopter among ALL the municipalities:",
    round(mean(n_dp_todos > 0), 3), "\n")                             

d2 |>                                                                 # By state
  group_by(state) |>
  summarise(n_muni = n(),                                         # N of all the municipalities in the state for which we have data
            w_adoption = sum(n_dp > 0, na.rm = TRUE),               # With at least one adopter
            dp_rate_med = median(dp_rate, na.rm = TRUE),          # Median adoption rate where defined
            .groups = "drop") |>
  arrange(desc(dp_rate_med)) |>                                      
  print(n = Inf)

print(ggplot(d2, aes(dp_rate)) +                                      # histogram of the adoption rate
        geom_histogram(bins = 40, na.rm = TRUE) +
        labs(x = "Ejidos w. dominio pleno / measured ejidos", y = "Municipalities"))


cat("Median dp rate among adopters (dp_rate > 0):",
    round(median(d2$dp_rate[d2$dp_rate > 0], na.rm = TRUE), 3), "\n")   # median rate among adopters only

# ==============================================================
# 6. ADOPTION VARIABILITY between states
# ==============================================================

d2 |>
  filter(n_meas >= 3) |>                      # Drop municipalities with fewer than 3 measured nuclei
  group_by(state) |>
  summarise(n_mun = n(),                      # Municipalities left
            nuclei = sum(n_meas),             # Total measured nuclei (~sample size)
            median_meas = median(n_meas),     # Typical number of nuclei per municipality
            share_adopt = mean(n_dp > 0),     # Share with at least one adopter
            sd_rate = sd(dp_rate),
            iqr_rate = IQR(dp_rate),
            .groups = "drop") |>
  arrange(desc(n_mun)) |>
  print(n = Inf)

d2 |>
  filter(n_meas > 0) |>                       # Municipalities with measured nuclei
  group_by(state) |>
  summarise(n_mun = n(),                      # Municipalities
            nuclei = sum(n_meas),             # Total measured nuclei
            adopters = sum(n_dp),             # Total adopting nuclei
            pooled_rate = adopters / nuclei,  # Overall share of nuclei that adopted
            .groups = "drop") |>
  arrange(desc(nuclei)) |>
  print(n = Inf)

# ==============================================================
# 7. CREATE FINAL DATASET FOR EDO MX
# ==============================================================

EdoMX <- d2 %>%
  filter(state == "mexico") %>%
  mutate(w_3measnucl = if_else(n_meas >= 3, 1, 0)) %>%
  # Drop the post-1990 split municipalities: their counts are already folded
  # into Chalco, Tejupilco and San Felipe del Progreso (step 4c), so keeping
  # them here would double-count those nuclei
  filter(!muni %in% c("valle de chalco solidaridad", "luvianos", "san jose del rincon")) %>%
  select(!c("key", "state", "place"))

# ==============================================================
# 8. SAVE AND CHECK AGAINST THE FUNCTION-BASED VERSION
# ==============================================================
write.xlsx(EdoMX, "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censoejidal2007/EdoMX_CensoEjidal2007_FINAL2.xlsx")                 
           