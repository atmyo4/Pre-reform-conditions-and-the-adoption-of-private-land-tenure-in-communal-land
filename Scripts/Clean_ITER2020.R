library(openxlsx)
library(readxl)
library(dplyr)

ITER1990 <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/ITER_15XLS90.xls")
ITER2000 <- read.csv("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/ITER1990-2000/cgpv2000_iter_15/conjunto_de_datos/cgpv2000_iter_15.csv")

ITER1990 <- ITER1990 %>% 
  select(ENTIDAD, NOM_ENT, MUN, NOM_MUN, LOC, NOM_LOC, LONGITUD, LATITUD, ALTITUD) %>% 
  filter(LOC == "0001")

ITER2000 <- ITER2000 %>% 
  select(entidad, nom_ent, mun, nom_mun, loc, nom_loc, longitud, latitud, altitud, pobtot) %>% 
  filter(loc == "1")