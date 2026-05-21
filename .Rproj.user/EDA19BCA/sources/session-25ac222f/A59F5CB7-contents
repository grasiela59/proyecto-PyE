library(tidyverse)
#=======leer los dataset =====================
df_analisis <- read_csv("df_analisis_final.csv")
dataset_final <- read_csv("dataset_final.csv")
#====Exploracion dataset============================

head(dataset_final)
tail(dataset_final)
names(dataset_final)
view(dataset_final)
str(dataset_final)#estructura completa

head(df_analisis)
tail(df_analisis)
names(df_analisis)
view(df_analisis)
str(df_analisis)#estructura completa
unique(df_analisis$tipo_glaciar)
unique(df_analisis$provincia)


#Superficie total por provincia

tabla_provincias <- df_analisis %>%
  group_by(provincia) %>%
  summarise(superficie_total = sum(superficie_km2, na.rm = TRUE)) %>%
  arrange(desc(superficie_total))

print(tabla_provincias)
tabla_provincias
#=========================="
#Superficie total por tipo de glaciar
tabla_tipos_glaciares <- df_analisis %>%
  group_by(tipo_glaciar) %>%
  summarise(superficie_total = sum(superficie_km2, na.rm = TRUE)) %>%
  arrange(desc(superficie_total))
print(tabla_tipos_glaciares)

#==========================
#visualizacion por provincia y tipo de glaciar
grafico_glaciares <-ggplot(df_analisis, aes(x = reorder(provincia, superficie_km2, sum),
                        y = superficie_km2, fill = tipo_glaciar)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Superficie de Glaciares por Provincia y Tipo",
    subtitle = "Inventario Nacional de Glaciares (2023)",
    x = "Provincia",
    y = "Superficie (km²)",
    fill = "Tipo de Glaciar"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

#====guardar grafico(guardado)no-ejecutar================
ggsave("graficos/glaciar_provincia_tipo.png",
       grafico_glaciares,
       width = 10, height = 7, dpi = 300)
#===============================
#ver grafico

file.show("graficos/glaciar_provincia_tipo.png")
#==============================0

#analisis del estado de proteccion ambiental

df_proteccion <- dataset_final %>%


  select(provincia, glaciares_en_app, glaciares_en_apn,
         superficie_glaciares_en_ap, superficie_total_glaciar_por_provincia) %>%
  distinct() %>%
  mutate(
    superficie_sin_proteccion =
      superficie_total_glaciar_por_provincia - superficie_glaciares_en_ap,
    superficie_sin_proteccion = ifelse(superficie_sin_proteccion < 0, 0,
                                       superficie_sin_proteccion)
  ) %>%
  pivot_longer(
    cols = c(glaciares_en_app, glaciares_en_apn, superficie_sin_proteccion),
    names_to = "estado_proteccion",
    values_to = "km2"
  ) %>%
  mutate(
    estado_proteccion = case_when(
      estado_proteccion == "glaciares_en_app" ~ "Área Protegida Provincial",
      estado_proteccion == "glaciares_en_apn" ~ "Área Protegida Nacional",
      estado_proteccion == "superficie_sin_proteccion" ~ "Sin Protección Legal",
      TRUE ~ estado_proteccion
    )
  ) %>%
  filter(km2 > 0)

print(df_proteccion)


#grafico de proteccion
grafico_proteccion <-ggplot(df_proteccion, aes(x = reorder(provincia, km2, sum),
                          y = km2, fill = estado_proteccion)) +
  geom_col(color = "white", linewidth = 0.2) +
  scale_fill_manual(values = c(
    "Área Protegida Nacional" = "#2ca02c",
    "Área Protegida Provincial" = "#bcbd22",
    "Sin Protección Legal" = "#d62728"
  )) +
  coord_flip() +
  labs(
    title = "Superficie de Glaciares según Estado de Protección",
    subtitle = "Comparación por provincia (2023)",
    x = "Provincia",
    y = "Superficie (km²)",
    fill = "Estado de Conservación"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")


#===========guardar grafico===(guardado)=

ggsave("graficos/glaciares_proteccion.png",
       grafico_proteccion,
       width = 10, height = 7, dpi = 300)

#======ver grafico===========
file.show("graficos//glaciares_proteccion.png")

#=============================================0









