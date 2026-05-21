pacman::p_load(
  tidyverse,   # manipulación y visualización
  janitor,     # limpieza de nombres
  stringi      # normalización de texto
)

# Carga de los datasets originales
df_tipo <- read_delim(
  "agg_c_glaciarestipo_pcia.csv",
  delim = ";",
  locale = locale(decimal_mark = ",", grouping_mark = ".")
) %>%
  clean_names() %>%
  distinct()

df_anp <- read_delim(
  "agg_b_glaciaresanp_nuevo_2023.csv",
  delim = ";"
) %>%
  clean_names()
