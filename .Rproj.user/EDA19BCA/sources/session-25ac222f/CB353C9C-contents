library(tidyverse)
#Integración de los datasets

#Se crea una columna auxiliar pcia_match en ambas tablas
#y se realiza un full join, conservando toda la información disponible.

dataset_final <- df_tipo %>%
  mutate(pcia_match = normalizar_pcia(provincia)) %>%
  full_join(
    df_anp %>% mutate(pcia_match = normalizar_pcia(provincia)),
    by = "pcia_match",
    suffix = c("_tipo", "_anp")
  ) %>%
  mutate(provincia = coalesce(provincia_tipo, provincia_anp)) %>%
  select(provincia, everything(), -pcia_match, -provincia_tipo, -provincia_anp)

dataset_final <- dataset_final %>%
  mutate(
    provincia = if_else(
      str_detect(provincia, regex("tierra del fuego", ignore_case = TRUE)),
      "Tierra del Fuego-At-IS",
      provincia
    )
  )

write_csv(dataset_final, "dataset_final.csv")

#Transformación a formato largo y análisis descriptivo
#Para facilitar el análisis, se reorganizan las superficies
#por tipo de glaciar en formato long:

df_analisis <- dataset_final %>%
  pivot_longer(
    cols = contains("superficie_"),
    names_to = "tipo_glaciar",
    values_to = "superficie_km2"
  ) %>%
  mutate(
    tipo_glaciar = str_remove(tipo_glaciar, "superficie_"),
    tipo_glaciar = str_remove(tipo_glaciar, "_km2"),
    tipo_glaciar = str_replace_all(tipo_glaciar, "_", " "),
    tipo_glaciar = str_to_title(tipo_glaciar)
  ) %>%
  filter(superficie_km2 > 0)

unique(df_analisis$tipo_glaciar)#quedaron mezclados
tipos_validos <- c(
  "Glaciar Descubierto",
  "Glaciar Cubierto",
  "Glaciar Escombros",
  "Glaciar Cubierto Glaciar Escombros",
  "Manchon Nieve"
)

#filtramos
df_analisis <- df_analisis %>%
  filter(tipo_glaciar %in% tipos_validos)
unique(df_analisis)

#renombrar  tierra del fuego....

df_analisis <- df_analisis %>%
  mutate(
    provincia = if_else(
      provincia == "Tierra del Fuego,Antartida e Islas del Atlantico Sur",
      "Tierra del Fuego-At-IS",
      provincia
    )
  )
#-GUARDAR DATASET analisi_final------
write_csv(df_analisis, "df_analisis_final.csv")

