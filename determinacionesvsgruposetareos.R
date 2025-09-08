# ------LIBRERIAS--------
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

# ------CARGAR BASE-------

dfnom <- read_csv("UC_IRAG_SAN_JUAN.csv")

#-----CREACION DE LA NUEVA BASE LIMPIA-------

base_limpia <- dfnom %>%
  dplyr::filter(CLASIFICACION_MANUAL != "Caso invalidado por epidemiología")


# -----Ordenar los grupos etarios------

orden_edades <- c(
  "0 a 2 Meses", "3 a 5 Meses", "6 a 11 Meses", "12 a 23 Meses",
  "02 a 04 Años", "05 a 09 Años", "10 a 14 Años", "15 a 19 Años",
  "20 a 24 Años", "25 a 29 Años", "30 a 34 Años", "35 a 39 Años",
  "40 a 44 Años", "45 a 49 Años", "50 a 54 Años", "55 a 59 Años",
  "60 a 64 Años", "65 a 69 Años", "70 a 74 Años", "75 y más Años"
)

base_limpia$EDAD_UC_IRAG <- factor(
  base_limpia$EDAD_UC_IRAG,
  levels = orden_edades,
  ordered = TRUE
)

# ------Preparar los datos virales positivos-----------

base_virus_edad <- base_limpia %>%
  select(EDAD_UC_IRAG, INFLUENZA_FINAL, VSR_FINAL, COVID_19_FINAL) %>%
  mutate(
    COVID_19_FINAL = ifelse(COVID_19_FINAL == "Positivo", "Positivo COVID", COVID_19_FINAL)
  ) %>%
  pivot_longer(
    cols = c(INFLUENZA_FINAL, VSR_FINAL, COVID_19_FINAL),
    names_to = "virus_tipo",
    values_to = "virus_resultado"
  ) %>%
  filter(
    !virus_resultado %in% c("Negativo", "Sin resultado"),
    !is.na(EDAD_UC_IRAG)
  )

# ------- Crear el gráfico de barras apiladas-------------

ggplot(base_virus_edad, aes(x = EDAD_UC_IRAG, fill = virus_resultado)) +
  geom_bar(position = "stack") +
  labs(
    title = "Detecciones virales positivas por grupo etario",
    x = "Grupo etario",
    y = "Número de casos",
    fill = "Resultado viral"
  ) +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "top"
  )
