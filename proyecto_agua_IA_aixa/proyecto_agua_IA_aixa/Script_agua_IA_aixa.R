
# ============================================================
# PROYECTO: La evolución de la inversión en el sector del agua
# y su relación con la inteligencia artificial
#
# Autora: Aixa
# Pregunta individual:
# ¿Qué papel está teniendo la inteligencia artificial
# en la modernización del sector del agua?
# ============================================================


# 1. PREPARACIÓN DEL ENTORNO DE TRABAJO

# 1.1. CARGA DE PAQUETES
library(dplyr)
library(ggplot2)
library(eurostat)
library(dplyr)

# 2. IMPORTACIÓN DE LOS DATOS

datos_ia <- rio::import("./datos/isoc_eb_ain2__custom_25099483_linear_2_0.csv")

# 3. EXPLORACIÓN INICIAL

head(datos_ia)

# 4. COMPROBAR LAS CATEGORÍAS DISPONIBLES

dplyr::distinct(
  datos_ia,
  nace_r2,
  `Statistical classification of economic activities in the European Community (NACE Rev. 2)`
)

dplyr::distinct(datos_ia, indic_is, `Information society indicator`)


# 5. FILTRAR LOS DATOS DE INTERÉS

datos_ia_filtrados <- datos_ia |>
  dplyr::filter(
    geo == "ES",
    nace_r2 == "E",
    indic_is == "E_AI_TANY"
  )


head(datos_ia_filtrados)

# 6. VISUALIZAR LOS AÑOS Y SUS VALORES

datos_ia_filtrados |>
  dplyr::select(
    TIME_PERIOD,
    OBS_VALUE,
    OBS_FLAG
  )

# 7. GUARDAR LOS DATOS FILTRADOS

rio::export(
  datos_ia_filtrados,
  "./datos/datos_ia_agua_españa.csv"
)


# 8. ANÁLISIS DE LA EVOLUCIÓN

datos_ia_filtrados |>
  dplyr::filter(!is.na(OBS_VALUE)) |>
  dplyr::select(TIME_PERIOD, OBS_VALUE)


# 9. CÁLCULO DE LA VARIACIÓN

incremento <- 17.82 - 9

crecimiento <- ((17.82 - 9) / 9) * 100

incremento
crecimiento


# 10. REPRESENTACIÓN GRÁFICA

datos_ia_filtrados |>
  dplyr::filter(!is.na(OBS_VALUE)) |>
  ggplot(aes(x = factor(TIME_PERIOD), y = OBS_VALUE)) +
  geom_col(fill = "#397B83", width = 0.6) +
  geom_text(
    aes(label = paste0(OBS_VALUE, "%")),
    vjust = -0.5,
    size = 5
  ) +
  labs(
    title = "La adopción de inteligencia artificial en el sector",
    subtitle = "España | Actividades de agua, saneamiento y residuos",
    x = "Año",
    y = "Empresas que utilizan IA (%)",
    caption = "Fuente: Eurostat, conjunto de datos isoc_eb_ain2"
  ) +
  scale_y_continuous(
    limits = c(0, 22),
    breaks = seq(0, 20, 5)
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )


datos_ia |>
  dplyr::filter(
    geo == "ES",
    indic_is == "E_AI_TANY",
    TIME_PERIOD %in% c(2024, 2025),
    nace_r2 %in% c("E", "C10-S951_X_K")
  ) |>
  dplyr::select(
    nace_r2,
    TIME_PERIOD,
    OBS_VALUE
  )

datos_comparacion <- datos_ia |>
  dplyr::filter(
    geo == "ES",
    indic_is == "E_AI_TANY",
    TIME_PERIOD %in% c(2024, 2025),
    nace_r2 %in% c("E", "C10-S951_X_K")
  ) |>
  dplyr::mutate(
    actividad = dplyr::if_else(
      nace_r2 == "E",
      "Agua, saneamiento y residuos",
      "Conjunto de empresas"
    )
  )

ggplot(datos_comparacion,
       aes(x = factor(TIME_PERIOD),
           y = OBS_VALUE,
           fill = actividad)) +
  geom_col(position = "dodge", width = 0.7) +
  labs(
    title = "Adopción de inteligencia artificial en España",
    subtitle = "Comparación entre la sección E y el conjunto empresarial",
    x = "Año",
    y = "Empresas que utilizan IA (%)",
    fill = "Actividad",
    caption = "Fuente: Eurostat, isoc_eb_ain2"
  ) +
  theme_minimal()

