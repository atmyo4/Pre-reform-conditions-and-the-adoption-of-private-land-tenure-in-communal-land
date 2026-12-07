library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringi)
library(writexl)

econ <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censopobyviv1990/CPyV90_Mex_Caracteristicas_economicas.xlsx", sheet = "CPyV90_Mex_EMP6", col_names = FALSE, skip = 10)
names(econ) <- c("state", "muni", "sex", "sector", "employedpop", "employee_worker", "daylaborer_farmhand", "selfemployed", "employer_bowner", "unpaidfamworker", "notspecified")

edu <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censopobyviv1990/CPyV90_Mex_Caracteristicas_educativas.xlsx", sheet = "CPyV90_Mex_EDU2", col_names = FALSE, skip = 8)
names(edu) <- c("state", "muni", "age_group", "pop15plus_total", "pop15plus_male", "pop15plus_female", "literate_total", "literate_male", "literate_female", "illiterate_total", "illiterate_male", "illiterate_female", "notspecified_total", "notspecified_male", "notspecified_female")

lang <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censopobyviv1990/CPyV90_Mex_Lengua_indigena.xlsx", sheet = "CPyV90_Mex_LI1", col_names = FALSE, skip = 9)
names(lang) <- c("state", "muni", "sex", "age_group", "pop5plus", "speaksindigenous_total", "speaksindigenous_speaksspanish", "speaksindigenous_nospanish", "speaksindigenous_notspecified", "nospeaksindigenous", "notspecified")

mig <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censopobyviv1990/CPyV90_Mex_Migracion.xlsx", sheet = "CPyV90_Mex_MIG1", col_names = FALSE, skip = 7)
names(mig) <- c("state", "muni_residence", "birthplace", "birth_state", "totalpop", "male", "female")

pob1 <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censopobyviv1990/CPyV90_Mex_Poblacion.xlsx", sheet = "CPyV90_Mex_POB3", col_names = FALSE, skip = 6)
names(pob1) <- c("state", "muni", "locality_size", "totalpop", "male", "female")

pob2 <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censopobyviv1990/CPyV90_Mex_Poblacion.xlsx", sheet = "CPyV90_Mex_POB2", col_names = FALSE, skip = 6)
names(pob2) <- c("state", "muni", "age", "totalpop", "male", "female")

# Get Primary-sector share - (agriculture, livestock, forestry and fishing, divided by occupied population)
df_prim_sec <- econ %>%
  filter((sector == "Agricultura, ganadería, silvicultura y pesca" | sector == "Total" | sector == "No especificado") & sex == "Total") %>%
  mutate(sector = recode(sector, "Agricultura, ganadería, silvicultura y pesca" = "agri_employedpop", "Total" = "total_employedpop", "No especificado" = "not_specified")) %>% 
  select(muni, sector, employedpop) %>%
  pivot_wider(names_from = sector, values_from = employedpop) %>% 
  mutate(primary_sector_share_corrected = agri_employedpop / (total_employedpop - not_specified),
         primary_sector_share = agri_employedpop / total_employedpop,
         prop = primary_sector_share/primary_sector_share_corrected) %>% 
  filter(muni != "Total entidad") 

# Get smallholder farming - (own-account + unpaid family workers) / (agricultural workers minus those with unspecified labor status)
df_smallh_farming <- econ %>%
  filter(sector == "Agricultura, ganadería, silvicultura y pesca" & sex == "Total") %>%
  mutate(smallh_farming_share_corrected = (selfemployed + unpaidfamworker) / (employedpop - notspecified),
         smallh_farming_share = (selfemployed + unpaidfamworker) / employedpop,
         prop = smallh_farming_share / smallh_farming_share_corrected) %>%
  select(muni, employedpop, selfemployed, unpaidfamworker, notspecified, smallh_farming_share, smallh_farming_share_corrected, prop) %>%
  filter(muni != "Total entidad")

# Distribution of prop across municipalities 
ggplot(df_prim_sec, aes(x = prop)) +
  geom_histogram(bins = 30) +
  labs(title = "Distribution of prop across municipios - df_prim_sec", x = "prop", y = "count")

ggplot(df_smallh_farming, aes(x = prop)) +
  geom_histogram(bins = 30) +
  labs(title = "Distribution of prop across municipios - df_smallh_farming", x = "prop", y = "count")

# Get literacy - literate_total / (pop15plus_total - notspecified_total)
df_literacy <- edu %>%
  filter(age_group == "De 15 años y más") %>%
  mutate(literacy_rate = literate_total / (pop15plus_total - notspecified_total)) %>%
  select(muni, pop15plus_total, literate_total, notspecified_total, literacy_rate) %>%
  filter(muni != "Total entidad")

# Get indigenous-language-speaker shares - split by whether they also speak
# Spanish (bilingual) or not (monolingual), each as a share of
# (pop5plus - notspecified)
df_indigenous <- lang %>%
  filter(sex == "Total" & age_group == "De 5 años y más") %>%
  mutate(indigenous_bilingual_share = speaksindigenous_speaksspanish / (pop5plus - notspecified),
         indigenous_monolingual_share = speaksindigenous_nospanish / (pop5plus - notspecified)) %>%
  select(muni, pop5plus, speaksindigenous_total, speaksindigenous_speaksspanish,
         speaksindigenous_nospanish, notspecified, indigenous_bilingual_share, indigenous_monolingual_share) %>%
  filter(muni != "Total entidad")

# Get migration shares - born in another state, and born in another country,
# each as a separate share of (total population - those with unspecified birthplace)
df_mig_df <- mig %>%
  group_by(muni_residence) %>%
  summarize(
    born_other_state = sum(totalpop[birthplace == "Nacidos en otra entidad" & birth_state == "Total"]),
    born_abroad = sum(totalpop[birthplace == "Nacidos en otro país" & birth_state == "Total"]),
    total_pop = sum(totalpop[birthplace == "Población total" & birth_state == "Total"]),
    unspecified = sum(totalpop[birthplace == "No especificado" & birth_state == "Total"]),
    .groups = "drop"
  ) %>%
  mutate(mig_other_state_share = born_other_state / (total_pop - unspecified),
         mig_abroad_share = born_abroad / (total_pop - unspecified)) %>%
  filter(muni_residence != "Total entidad")

# Get locality size - share of population in localities under 2,500 inhabitants and in localities of 20,000+ inhabitants
df_locality_size <- pob1 %>%
  filter(muni != "Total entidad") %>%
  select(muni, locality_size, totalpop) %>%
  pivot_wider(names_from = locality_size, values_from = totalpop, values_fill = 0) %>%
  mutate(
    pop_i = `Total de localidades`,
    pop_rural_i = `1 - 99 hab.` + `100 - 499 hab.` + `500 - 999 hab.` + `1 000 - 1 999 hab.` + `2 000 - 2 499 hab.`,
    pct_rural_2500_i = pop_rural_i / pop_i,
    pop_20k_i = `20 000 - 49 999 hab.` + `50 000 - 99 999 hab.` + `100 000 - 499 999 hab.` + `500 000 - 999 999 hab.` + `1 000 000 y más hab.`,
    pct_loc_20k_i = pop_20k_i / pop_i
  )

# Get sex ratio 20-44 - men aged 20-44 / women aged 20-44
df_sexratio <- pob2 %>%
  filter(age %in% c("20 - 24 años", "25 - 29 años", "30 - 34 años", "35 - 39 años", "40 - 44 años")) %>%
  group_by(muni) %>%
  summarize(men_20_44 = sum(male), women_20_44 = sum(female), .groups = "drop") %>%
  mutate(sexratio_20_44_i = men_20_44 / women_20_44) %>%
  filter(muni != "Total entidad")

# Scale all computed ratios to per-100 terms
df_prim_sec <- df_prim_sec %>%
  mutate(primary_sector_share_corrected = primary_sector_share_corrected * 100,
         primary_sector_share = primary_sector_share * 100)

df_smallh_farming <- df_smallh_farming %>%
  mutate(smallh_farming_share_corrected = smallh_farming_share_corrected * 100,
         smallh_farming_share = smallh_farming_share * 100)

df_literacy <- df_literacy %>%
  mutate(literacy_rate = literacy_rate * 100)

df_indigenous <- df_indigenous %>%
  mutate(indigenous_bilingual_share = indigenous_bilingual_share * 100,
         indigenous_monolingual_share = indigenous_monolingual_share * 100)

df_mig_df <- df_mig_df %>%
  mutate(mig_other_state_share = mig_other_state_share * 100,
         mig_abroad_share = mig_abroad_share * 100)

df_locality_size <- df_locality_size %>%
  mutate(pct_rural_2500_i = pct_rural_2500_i * 100,
         pct_loc_20k_i = pct_loc_20k_i * 100)

df_sexratio <- df_sexratio %>%
  mutate(sexratio_20_44_i = sexratio_20_44_i * 100)

# Check that all dfs have the same number of rows and cover the same municipalities
muni_lists <- list(
  df_prim_sec = df_prim_sec$muni,
  df_smallh_farming = df_smallh_farming$muni,
  df_literacy = df_literacy$muni,
  df_indigenous = df_indigenous$muni,
  df_mig_df = df_mig_df$muni_residence,
  df_locality_size = df_locality_size$muni,
  df_sexratio = df_sexratio$muni
)

row_counts <- sapply(muni_lists, length)
cat("Row counts:\n"); print(row_counts)

if (length(unique(row_counts)) > 1) {
  cat("Mismatch: data frames do not all have the same number of rows.\n")
} else {
  cat("All data frames have the same number of rows (", unique(row_counts), ").\n", sep = "")
}

all_munis <- Reduce(union, muni_lists)
mismatch_found <- FALSE
for (nm in names(muni_lists)) {
  missing <- setdiff(all_munis, muni_lists[[nm]])
  if (length(missing) > 0) {
    mismatch_found <- TRUE
    cat(nm, "is missing", length(missing), "municipio(s):", paste(missing, collapse = ", "), "\n")
  }
}
if (!mismatch_found) {
  cat("All data frames cover the same set of municipalities.\n")
}

# Merge all data frames into one, by municipality
df_prim_sec <- df_prim_sec %>% rename(prop_prim_sec = prop)
df_smallh_farming <- df_smallh_farming %>% rename(prop_smallh_farming = prop, notspecified_smallh_farming = notspecified)
df_indigenous <- df_indigenous %>% rename(notspecified_lang = notspecified)
df_mig_df <- df_mig_df %>% rename(muni = muni_residence)

df_all <- Reduce(function(x, y) full_join(x, y, by = "muni"),
                  list(df_prim_sec, df_smallh_farming, df_literacy, df_indigenous, df_mig_df, df_locality_size, df_sexratio))

# Split muni into a numerical key and a lowercase, accent-free name
df_all <- df_all %>%
  separate(muni, into = c("muni_key", "muni_name"), sep = " ", extra = "merge") %>%
  mutate(muni_key = as.integer(muni_key),
         muni_name = stri_trans_general(toupper(muni_name), "Latin-ASCII")) %>%
  relocate(muni_key, muni_name)

# Write the Main (headline indicators) and Supp (every calculated/support variable) tabs
df_main <- df_all %>%
  select(muni_key, muni_name, primary_sector_share,
         indigenous_bilingual_share, indigenous_monolingual_share,
         mig_other_state_share, mig_abroad_share, pct_rural_2500_i)

write_xlsx(list(Main = df_main, Supp = df_all),
           path = "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/censopobyviv1990/CPyV90_Mex_Municipal_Indicators_FINAL.xlsx")
