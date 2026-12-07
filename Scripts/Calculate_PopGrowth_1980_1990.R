library(readxl)
library(dplyr)
library(stringi)
library(writexl)

################################################################################
# Compare 1990 and 1980 municipal-level population for the State of Mexico and
# compute the annualized growth rate growth_i = ln(p_total_1990_i / p_total_1980_i) / 10.
# Municipios with no counterpart in either source are kept with NA in that
# source's population column, rather than being dropped.
################################################################################

norm <- function(x) stri_trans_general(tolower(trimws(x)), "Latin-ASCII")

# 1990: municipio-level total (MUN != state total "000", LOC == "0000" municipio total)
pop1990 <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/ITER_EDOMEX_15XLS90.xls") %>%
  filter(MUN != "000", LOC == "0000") %>%
  transmute(mun_code = MUN, nom_mun_1990 = norm(NOM_MUN), p_total_1990 = as.numeric(P_TOTAL))

# 1980: municipio-level total (Edad == "Total", excluding the state-wide "Total" row)
pop1980 <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/cpyv80_mex_poblacion.xlsx",
                       sheet = "CPyV80_Mex_Pob1", col_names = FALSE, skip = 6)
names(pop1980) <- c("entidad", "municipio", "edad", "total", "hombres", "mujeres")

pop1980 <- pop1980 %>%
  filter(edad == "Total", municipio != "Total") %>%
  transmute(mun_code = substr(municipio, 1, 3),
            nom_mun_1980 = norm(trimws(substr(municipio, 5, nchar(municipio)))),
            p_total_1980 = total)

# Merge by mun_code; municipios without a counterpart in either year keep NA
# in that year's population column
df_pop_growth <- full_join(pop1980, pop1990, by = "mun_code") %>%
  mutate(nom_mun = coalesce(nom_mun_1990, nom_mun_1980),
         growth_i = log(p_total_1990 / p_total_1980) / 10) %>%
  select(mun_code, nom_mun, p_total_1980, p_total_1990, growth_i) %>%
  arrange(mun_code)

write_xlsx(list(Main = df_pop_growth),
           path = "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/PopGrowth_FINAL.xlsx")
