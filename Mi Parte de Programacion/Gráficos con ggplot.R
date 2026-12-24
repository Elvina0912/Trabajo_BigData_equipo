library(tidyverse)
library(janitor)
library(ggplot2)
#Gráfico 1: Evolución mundial de la inversión en el sector del agua

# Comprobar si existe el agregado mundial
banco_mundial_limpia %>%
  filter(codigo_pais == "WLD")

#Comprobar los países disponibles
banco_mundial_limpia %>%
  distinct(pais, codigo_pais) %>%
  arrange(pais) %>%
  print(n = Inf)

#limpieza adicional del banco mundial

# Identificar los nombres correspondientes a agregados

agregados <- c(
  "TEA", "EAP", "IBD", "LTE", "LCN",
  "LAC", "TLA", "MIC", "SAS", "TSA",
  "UMC"
)

# Eliminar los agregados de la base de datos, no nos sirven

banco_mundial_paises <- banco_mundial_limpia %>%
  filter(!codigo_pais %in% agregados)

# Comprobar los países restantes

n_distinct(banco_mundial_paises$codigo_pais)

View(banco_mundial_paises)

#Ahora si, la creacion del grafico

inversion_mundial <- banco_mundial_paises %>%
  filter(anio >= 2000) %>%
  group_by(anio) %>%
  summarise(
    inversion_total = sum(inversion, na.rm = TRUE),
    numero_paises = n_distinct(codigo_pais),
    .groups = "drop"
  ) %>%
  mutate(
    inversion_millones = inversion_total / 1000000
  ) %>%
  arrange(anio)

View(inversion_mundial)


library(tidyverse)
library(scales)

p1 <- ggplot(
  inversion_mundial,
  aes(x = anio, y = inversion_millones)
) +
  geom_line(
    color = "#0077B6",
    linewidth = 1.2
  ) +
  geom_point(
    color = "#023E8A",
    size = 2
  ) +
  scale_x_continuous(
    breaks = seq(2000, 2025, 5)
  ) +
  scale_y_continuous(
    labels = label_number(
      big.mark = ".",
      decimal.mark = ","
    )
  ) +
  labs(
    title = "Evolución internacional de la inversión en agua",
    subtitle = "Inversión en proyectos con participación privada",
    x = "Año",
    y = "Inversión (millones de dólares corrientes)",
    caption = "Fuente: elaboración propia a partir del Banco Mundial"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(face = "italic"),
    panel.grid.minor = element_blank()
  )

p1



#Gráfico 2

# Calcular la tasa de variación interanual

variacion_mundial <- inversion_mundial %>%
  arrange(anio) %>%
  mutate(
    variacion_anual = if_else(
      anio - lag(anio) == 1 & lag(inversion_total) > 0,
      ((inversion_total / lag(inversion_total)) - 1) * 100,
      NA_real_
    )
  ) %>%
  filter(!is.na(variacion_anual))

View(variacion_mundial)


# Gráfico de variación interanual

p2 <- ggplot(
  variacion_mundial,
  aes(
    x = anio,
    y = variacion_anual,
    fill = variacion_anual >= 0
  )
) +
  geom_col(width = 0.75) +
  
  geom_hline(
    yintercept = 0,
    color = "black",
    linewidth = 0.5
  ) +
  
  scale_fill_manual(
    values = c(
      "TRUE" = "#2E8B57",
      "FALSE" = "#C0392B"
    ),
    breaks = c("TRUE", "FALSE"),
    labels = c("Crecimiento", "Contracción")
  ) +
  
  scale_x_continuous(
    breaks = seq(2001, 2024, 2)
  ) +
  
  scale_y_continuous(
    labels = label_number(
      suffix = "%",
      decimal.mark = ","
    )
  ) +
  
  labs(
    title = "Variación interanual de la inversión en agua",
    subtitle = "Tasas de crecimiento y contracción (2001-2024)",
    x = "Año",
    y = "Variación interanual (%)",
    fill = "Evolución",
    caption = "Fuente: elaboración propia a partir del Banco Mundial"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(face = "italic"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

p2


#Grafico 3

# Seleccionar los cinco países con mayor inversión de agua acumulada, prepraracion de datos 

top5_paises <- banco_mundial_paises %>%
  filter(anio >= 2000, anio <= 2024) %>%
  group_by(pais) %>%
  summarise(
    inversion_acumulada = sum(inversion, na.rm = TRUE),
    anios_disponibles = n_distinct(anio),
    .groups = "drop"
  ) %>%
  arrange(desc(inversion_acumulada)) %>%
  slice_head(n = 5) %>%
  mutate(
    inversion_millones = inversion_acumulada / 1000000
  )

View(top5_paises)

top5_paises


# Grafico hecho 

# Seleccionar la serie temporal de los cinco países

evolucion_top5 <- banco_mundial_paises %>%
  filter(
    pais %in% top5_paises$pais,
    anio >= 2000,
    anio <= 2024
  ) %>%
  mutate(
    inversion_millones = inversion / 1000000
  ) %>%
  group_by(pais) %>%
  complete(anio = 2000:2024) %>%
  ungroup() %>%
  arrange(pais, anio)

View(evolucion_top5)



p3 <- ggplot(
  evolucion_top5,
  aes(
    x = anio,
    y = inversion_millones,
    color = pais,
    group = pais
  )
) +
  
  geom_line(linewidth = 1.1) +
  
  geom_point(size = 1.8, na.rm = TRUE) +
  
  scale_color_brewer(palette = "Dark2") +
  
  scale_x_continuous(
    breaks = seq(2000, 2024, 4)
  ) +
  
  scale_y_continuous(
    labels = label_number(
      big.mark = ".",
      decimal.mark = ","
    )
  ) +
  
  labs(
    title = "Evolución de la inversión en los principales países",
    subtitle = "Cinco países con mayor inversión acumulada (2000-2024)",
    x = "Año",
    y = "Inversión (millones de dólares corrientes)",
    color = "País",
    caption = "Fuente: elaboración propia a partir del Banco Mundial"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(face = "italic"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

p3


#Grafico 4

# Calcular la inversión acumulada por país

ranking_paises <- banco_mundial_paises %>%
  filter(anio >= 2000, anio <= 2024) %>%
  group_by(pais) %>%
  summarise(
    inversion_acumulada = sum(inversion, na.rm = TRUE),
    anios_disponibles = n_distinct(anio),
    .groups = "drop"
  ) %>%
  mutate(
    inversion_millones = inversion_acumulada / 1000000,
    porcentaje = inversion_acumulada /
      sum(inversion_acumulada) * 100
  ) %>%
  arrange(desc(inversion_acumulada))

View(ranking_paises)

# Seleccionar los diez principales países

top10_paises <- ranking_paises %>%
  slice_head(n = 10)

View(top10_paises)

#creacion del grafico

p4 <- ggplot(
  top10_paises,
  aes(
    x = reorder(pais, inversion_millones),
    y = inversion_millones
  )
) +
  
  geom_col(
    fill = "#0077B6",
    width = 0.7
  ) +
  
  geom_text(
    aes(
      label = paste0(round(porcentaje, 1), "%")
    ),
    hjust = -0.2,
    size = 3.8
  ) +
  
  coord_flip() +
  
  scale_y_continuous(
    labels = label_number(
      big.mark = ".",
      decimal.mark = ","
    ),
    expand = expansion(mult = c(0, 0.18))
  ) +
  
  labs(
    title = "Países con mayor inversión acumulada en agua",
    subtitle = "Ranking de los diez principales países (2000-2024)",
    x = "País",
    y = "Inversión acumulada (millones de dólares corrientes)",
    caption = "Fuente: elaboración propia a partir del Banco Mundial"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(face = "italic"),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank()
  )

p4


#GRAFICO 5

# Comprobar la base de datos del INE

View(ine_agua_limpia)

str(ine_agua_limpia)

range(ine_agua_limpia$anio)

summary(ine_agua_limpia$inversion)

# Comprobar duplicados por año

ine_agua_limpia %>%
  count(anio) %>%
  filter(n > 1)


#realizacion grafico 5
inversion_espana <- ine_agua_limpia %>%
  mutate(
    anio = as.integer(anio),
    inversion_millones = inversion / 1000000
  ) %>%
  arrange(anio)

p5 <- ggplot(
  inversion_espana,
  aes(x = anio, y = inversion_millones)
) +
  
  geom_area(
    fill = "#90CAF9",
    alpha = 0.4
  ) +
  
  geom_line(
    color = "#0077B6",
    linewidth = 1.2
  ) +
  
  geom_point(
    color = "#023E8A",
    size = 2.5
  ) +
  
  scale_x_continuous(
    breaks = seq(
      min(inversion_espana$anio),
      max(inversion_espana$anio),
      by = 2
    )
  ) +
  
  scale_y_continuous(
    labels = label_number(
      big.mark = ".",
      decimal.mark = ","
    )
  ) +
  
  labs(
    title = "Evolución de la inversión en aguas residuales en España",
    subtitle = "Inversión en gestión de aguas residuales",
    x = "Año",
    y = "Inversión (millones de euros corrientes)",
    caption = "Fuente: elaboración propia a partir del INE"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(face = "italic"),
    panel.grid.minor = element_blank()
  )

p5


# Calcular la variación interanual en España

variacion_espana <- inversion_espana %>%
  arrange(anio) %>%
  mutate(
    variacion_anual = if_else(
      anio - lag(anio) == 1 & lag(inversion_millones) > 0,
      (inversion_millones /
         lag(inversion_millones) - 1) * 100,
      NA_real_
    )
  )

View(variacion_espana)
