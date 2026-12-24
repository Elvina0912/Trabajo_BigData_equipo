
# Autora: Elvina
# Pregunta individual:
# ¿Existe una relación entre el crecimiento de la inversión en desarrollo 
# tecnológico, como aproximación al desarrollo de la IA, y la inversión 
# en el sector del agua en España?


### 1) PREPARACIÓN DEL ENTORNO Y CARGA DE DATOS

# Instalamos los paquetes 
install.packages("tidyverse")
install.packages("rio")
install.packages("janitor")
install.packages("readxl")
install.packages("ggplot2")

# Cargamos las herramientas
library(readxl) # para leer los archivos de Excel
library(tidyverse) # reune los paquetes para manipular datos (dplyr, tidyr) y hacer gráficos (ggplo2)
library(rio) # importa y exporta casi cualquier formato de archivo con una sola función
library(janitor) # limpia los datos
library(ggplot2)

# Importamos los datos necesarios de INE y Eurostat

wastewater_management <- rio::import("./datos/Wastewater_management.xlsx") 
aguas_residuales <- rio::import("./datos/Recog_trat_aguas_residuales.xlsx")  
agua_suministrada <- rio::import("./datos/Agua_suministrada_a_la_red.xlsx") 
inversion_aprox_IA <- rio::import("./datos/Inversion_IA_proxy.xlsx")  

### 2) PREPARACIÓN DE LOS DATOS DE INVERSIÓN

##2.1) Inversión en el sector del agua
wastewater_management <- na.omit(wastewater_management)

# Creamos una tabla limpia de inversión en agua

wastewater_limpia <- data.frame(
  año = 2015:2023,
  inversion_agua = as.numeric(
    unlist(wastewater_management[2, 2:10])
  ))

##2.2) Inversión en desarrollo tecnológico

# Creamos una tabla limpia de inversión tecnológica

inversion_limpia <- data.frame(
  año = 2015:2025,
  equipos_TIC = as.numeric(
    unlist(inversion_aprox_IA[12, 2:12])),
  investigacion_desarrollo = as.numeric(
    unlist(inversion_aprox_IA[29, 2:12])
  ))

##2.3) Unimos las dos tablas

# Unimos las tablas utilizando el año como referencia

datos_combinados_IA_AGUA <- inversion_limpia %>% 
  inner_join(wastewater_limpia, by = "año")


### 3) COMPARACIÓN ENTRE TECNOLOGÍA E INVERSIÓN EN AGUA 

## 3.1) Gráfico de evolución comparada

# Creamos índices con base 2015 = 100

comparacion <- datos_combinados_IA_AGUA %>%
  mutate(
    ID = investigacion_desarrollo /
      investigacion_desarrollo[1] * 100,
    TIC = equipos_TIC / equipos_TIC[1] * 100,
    Agua = inversion_agua /
      inversion_agua[1] * 100
  )

# Pasamos los indicadores a formato long

comparacion_long <- comparacion %>%
  select(año, ID, TIC, Agua) %>%
  pivot_longer(
    cols = c(ID, TIC, Agua),
    names_to = "indicador",
    values_to = "indice"
  )

# Representamos la evolución de las inversiones

ggplot(comparacion_long,
       aes(x = año, y = indice, color = indicador,
           group = indicador)) +
  geom_line(linewidth = 1) +
  geom_point() +
  labs(
    title = "Evolución de la inversión tecnológica y en agua",
    x = "Año",
    y = "Índice (2015 = 100)",
    color = "Indicador") +
  theme_minimal()

##3.2) Correlación entre las inversiones

# Correlación entre I+D e inversión en agua

cor(datos_combinados_IA_AGUA$investigacion_desarrollo,
  datos_combinados_IA_AGUA$inversion_agua)

# Correlación entre TIC e inversión en agua

cor(datos_combinados_IA_AGUA$equipos_TIC,
  datos_combinados_IA_AGUA$inversion_agua)

###4) PREPARACIÓN DE LOS DATOS DE AGUA SUMINISTRADA 

##4.1) Limpiamos la tabla

# Identificamos las comunidades autónomas
head(agua_suministrada, 21)

agua_suministrada <- agua_suministrada %>%
  mutate(
    ccaa = if_else(is.na(`2024`), ...1, NA_character_)
  ) %>%
  fill(ccaa) %>%
  filter(!is.na(`2024`))

agua_suministrada <- agua_suministrada %>%
  pivot_longer(
    cols = `2024`:`2000`,
    names_to = "año",
    values_to = "valor"
  )

agua_suministrada <- agua_suministrada %>%
  mutate(año = as.integer(año)) # para que el año se reconozca como un número y no texto

##4.3) Para las Comunidades Autónomas

ggplot(agua_suministrada %>%
    filter(ccaa != "Total Nacional"),
  aes(x = año, y = valor, color = ccaa, group = ccaa)
) +
  geom_line(linewidth = 0.8) +
  geom_point() +
  labs(
    title = "Evolución del agua suministrada por comunidades autónomas",
    x = "Año",
    y = "Volumen de agua (miles de m³)",
    color = "Comunidad autónoma"
  ) +
  theme_minimal()

# Para Total Nacional
# Seleccionamos únicamente los datos de España

agua_espana <- agua_suministrada %>%
  filter(ccaa == "Total Nacional")

# Creamos el gráfico??? se repita con lo de Nuria

ggplot(agua_suministrada %>%
         filter(ccaa == "Total Nacional"),
       aes(x = año, y = valor, group = 1)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    title = "Evolución del agua suministrada en España",
    x = "Año",
    y = "Volumen de agua (miles de m³)"
  ) +
  theme_minimal()



### 5)PREPARACIÓN DE LOS DATOS DE AGUAS RESIDUALES 
##5.1) Limpiamos la tabla

head(aguas_residuales, 21)

aguas_residuales <- aguas_residuales %>%
  mutate(
    ccaa = if_else(is.na(`2024`), ...1, NA_character_)
  ) %>%
  fill(ccaa) %>%
  filter(!is.na(`2024`))

aguas_residuales <- aguas_residuales %>%
  pivot_longer(
    cols = `2024`:`2000`,
    names_to = "año",
    values_to = "valor"
  )

aguas_residuales <- aguas_residuales %>%
  mutate(año = as.integer(año)) # para que el año se reconozca como un número y no texto

#5.2) Nos quedamos con aguas tratadas y reutilizadas
# Seleccionamos los datos de España

residuales_espana <- aguas_residuales %>%
  filter(ccaa == "Total Nacional")

aguas_residuales <- aguas_residuales %>%
  rename(indicador = `...1`) # cambiamos el nombre de primera columna para facilitar su demuestra

# Creamos el gráfico

aguas_espana <- aguas_residuales %>%
  filter(ccaa == "Total Nacional")

ggplot(aguas_espana,
       aes(x = año, y = valor, color = indicador, group = indicador)) +
  geom_line(linewidth = 1) +
  geom_point() +
  facet_wrap(~indicador, scales = "free_y") +
  labs(
    title = "Evolución de las aguas residuales en España",
    x = "Año",
    y = "Valor",
    color = "Indicador"
  ) +
  theme_minimal()

# Para las Comunidades Autónomas
# Comparamos los indicadores por comunidad en 2024

aguas_ccaa <- aguas_residuales %>%
  filter(ccaa != "Total Nacional")

ggplot(aguas_ccaa,
       aes(x = año, y = valor, color = ccaa, group = ccaa)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~indicador, scales = "free_y") +
  labs(
    title = "Evolución de las aguas residuales por comunidades autónomas",
    x = "Año",
    y = "Valor",
    color = "Comunidad autónoma"
  ) +
  theme_minimal()
