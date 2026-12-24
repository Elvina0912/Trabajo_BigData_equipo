# Instalar paquetes si no están instalados

paquetes <- c(
  "WDI",
  "janitor",
  "scales",
  "gt",
  "tidyverse",
  "rio"
)


# Cargar librerías

library(readr)
library(tidyverse)
library(janitor)
library(rio)


# ==========================================
# IMPORTACIÓN DE LA BASE DEL BANCO MUNDIAL
# ==========================================

# Establecer la ruta del archivo

ruta <- "./datos/banco_mundial_limpia.csv"


# Importar la base de datos sin saltar filas

datos_originales <- read_csv(
  ruta,
  show_col_types = FALSE
)


# Ver los datos

View(datos_originales)


# Comprobar las columnas

names(datos_originales)


# Ver las primeras filas

head(datos_originales)


# ==========================================
# PREPARACIÓN Y LIMPIEZA DE LOS DATOS
# ==========================================

# La base de datos ya se encuentra en formato largo,
# por lo que no es necesario utilizar pivot_longer().


# Comprobar que existen cuatro columnas

stopifnot(ncol(datos_originales) == 4)


# Si los encabezados son una observación,
# volver a importar sin eliminar la primera fila

if (!is.na(suppressWarnings(
  as.integer(names(datos_originales)[3])
))) {
  datos_originales <- read_csv(
    ruta,
    col_names = FALSE,
    show_col_types = FALSE
  )
}


# Asignar los nombres correctos a las columnas

names(datos_originales) <- c(
  "pais",
  "codigo_pais",
  "anio",
  "inversion"
)


# Convertir las variables al formato adecuado
# y eliminar valores ausentes

datos <- datos_originales %>%
  mutate(
    pais = as.character(pais),
    codigo_pais = as.character(codigo_pais),
    anio = as.integer(anio),
    inversion = as.numeric(inversion)
  ) %>%
  filter(
    !is.na(inversion),
    !is.na(anio),
    !is.na(pais),
    !is.na(codigo_pais)
  )


# ==========================================
# LIMPIEZA DE LA BASE DE DATOS
# ==========================================

# 1. Seleccionar las variables necesarias

datos_limpios <- datos %>%
  select(
    pais,
    codigo_pais,
    anio,
    inversion
  )


# 2. Eliminar espacios sobrantes

datos_limpios <- datos_limpios %>%
  mutate(
    pais = str_squish(pais),
    codigo_pais = str_squish(codigo_pais)
  )


# 3. Ordenar por país y año

datos_limpios <- datos_limpios %>%
  arrange(pais, anio)


# 4. Comprobar duplicados por país y año

duplicados <- datos_limpios %>%
  count(pais, anio) %>%
  filter(n > 1)

duplicados


# 5. Comprobar valores ausentes

colSums(is.na(datos_limpios))


# 6. Comprobar dimensiones y estructura

dim(datos_limpios)

str(datos_limpios)


# 7. Comprobar años disponibles

range(datos_limpios$anio)


# 8. Comprobar países y agregados disponibles

n_distinct(datos_limpios$pais)


# 9. Comprobar las primeras observaciones

head(datos_limpios)


# 10. Visualizar la base limpia

View(datos_limpios)


# Comprobar resultado

View(datos)


# ==========================================
# BASE DE DATOS DEFINITIVA DEL BANCO MUNDIAL
# ==========================================

# Crear la base definitiva

banco_mundial_limpia <- datos_limpios %>%
  select(
    pais,
    codigo_pais,
    anio,
    inversion
  ) %>%
  arrange(pais, anio)


# Comprobar la base

View(banco_mundial_limpia)


# Comprobar nombres de las columnas

names(banco_mundial_limpia)


# Comprobar primeras observaciones

head(banco_mundial_limpia)


# Comprobar dimensiones

dim(banco_mundial_limpia)


# Comprobar estructura

str(banco_mundial_limpia)


# Comprobar valores ausentes

colSums(is.na(banco_mundial_limpia))


# Comprobar duplicados por país y año

banco_mundial_limpia %>%
  count(pais, anio) %>%
  filter(n > 1)


# Comprobar años disponibles

range(banco_mundial_limpia$anio)


# Comprobar número de países y agregados

n_distinct(banco_mundial_limpia$pais)

# ==========================================
# BASE DE DATOS DEFINITIVA DEL BANCO MUNDIAL
# ==========================================

# Crear la base definitiva

banco_mundial_limpia <- datos_limpios %>%
  select(
    pais,
    codigo_pais,
    anio,
    inversion
  ) %>%
  arrange(pais, anio)


# Comprobar la base

View(banco_mundial_limpia)


# Comprobar nombres de las columnas

names(banco_mundial_limpia)


# Comprobar primeras observaciones

head(banco_mundial_limpia)


# Comprobar dimensiones

dim(banco_mundial_limpia)


# Comprobar estructura

str(banco_mundial_limpia)


# Comprobar valores ausentes

colSums(is.na(banco_mundial_limpia))


# Comprobar duplicados por país y año

banco_mundial_limpia %>%
  count(pais, anio) %>%
  filter(n > 1)


# Comprobar años disponibles

range(banco_mundial_limpia$anio)


# Comprobar número de países y agregados

n_distinct(banco_mundial_limpia$pais)

# 10. Visualizar la base final
View(datos_limpios)




# Comprobar resultado
View(datos)


# BASE DE DATOS DEL BANCO MUNDIAL LIMPIA

library(tidyverse)

# Crear base limpia definitiva

banco_mundial_limpia <- datos_limpios %>%
  select(
    pais,
    codigo_pais,
    anio,
    inversion
  ) %>%
  arrange(pais, anio)


# Comprobar la base

View(banco_mundial_limpia)


# Comprobar nombres de las columnas

names(banco_mundial_limpia)


# Comprobar dimensiones

dim(banco_mundial_limpia)


# Comprobar estructura

str(banco_mundial_limpia)


# Comprobar valores ausentes

colSums(is.na(banco_mundial_limpia))


# Comprobar duplicados por país y año

banco_mundial_limpia %>%
  count(pais, anio) %>%
  filter(n > 1)


# Comprobar años disponibles

range(banco_mundial_limpia$anio)


# Comprobar número de países y agregados

n_distinct(banco_mundial_limpia$pais)


# Comprobar primeras observaciones

head(banco_mundial_limpia)






# ==========================================
# 2. BASE DE DATOS DEL INE
# ==========================================

# Cargar librerías

library(tidyverse)
library(readr)
library(janitor)
library(rio)


# Importar la base de datos del INE

ine <- rio::import(
  "./datos/ine_agua_limpia.csv"
)


# Comprobar la base

View(ine)

names(ine)

head(ine)


# ==========================================
# LIMPIEZA DE LA BASE DE DATOS DEL INE
# ==========================================

# Asegurar el formato correcto de las variables

ine_agua_limpia <- ine %>%
  select(
    anio,
    inversion
  ) %>%
  mutate(
    anio = as.integer(anio),
    inversion = as.numeric(inversion)
  ) %>%
  filter(
    !is.na(anio),
    !is.na(inversion)
  ) %>%
  arrange(anio)


# Comprobar la base definitiva

View(ine_agua_limpia)


# Comprobar nombres de las columnas

names(ine_agua_limpia)


# Comprobar estructura

str(ine_agua_limpia)


# Comprobar dimensiones

dim(ine_agua_limpia)


# Comprobar valores ausentes

colSums(is.na(ine_agua_limpia))


# Comprobar años disponibles

range(ine_agua_limpia$anio)


# Comprobar duplicados por año

ine_agua_limpia %>%
  count(anio) %>%
  filter(n > 1)


# Comprobar primeras observaciones

head(ine_agua_limpia)


# Comprobar que ambas bases están guardadas

file.exists("./datos/banco_mundial_limpia.csv")

file.exists("./datos/ine_agua_limpia.csv")