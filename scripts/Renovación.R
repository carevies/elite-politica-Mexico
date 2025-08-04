##### Análisis de renovación

rm(list = ls()) 

library(readxl)
library(dplyr)
library(purrr)
library(tidyr)
library(tibble)
library(stringr)
library(lubridate)
library(lme4)
library(broom.mixed)
library(gtsummary)
library(flextable)

#Cargar dataset
politicos <- read_excel("data/politicos.xlsx")

#Preparar dataset
politicos <- politicos %>%
  mutate(
    nombre = nombre %>%
      str_to_lower() %>%                                  # a minúsculas
      stri_trans_general("Latin-ASCII") %>%               # quitar acentos
      str_replace_all("\\s+", " ") %>%                    # eliminar dobles espacios
      str_trim()                                          # quitar espacios al inicio y al final
  )

politicos <- politicos %>%
  mutate(
    anio_inicio = as.numeric(anio_inicio),               # convertir año inicial en número
    anio_fin = as.numeric(anio_fin)                      # convertir año inicial en número
  )

### Descriptivos

# Definir periodos electorales (ajusta los años según tus datos)
periodos <- seq(2000, 2025, by = 3)

# Calcular año de debut de cada político
politicos <- politicos %>%
  group_by(nombre) %>%
  mutate(debut = min(anio_inicio)) %>%
  ungroup()

# Calcular renovación por periodo
renovacion <- politicos %>%
  mutate(
    periodo = cut(anio_inicio, 
                  breaks = periodos,
                  labels = head(paste0(periodos, "-", periodos[-1]-1), -1),
                  include.lowest = TRUE)
  ) %>%
  filter(!is.na(periodo)) %>%
  group_by(periodo) %>%
  summarise(
    total_politicos = n_distinct(nombre),
    nuevos = sum(anio_inicio == debut),  # Solo primera aparición
    tasa_renovacion = (nuevos / total_politicos) * 100
  )

# Gráfico 
library(ggplot2)
ggplot(renovacion, aes(x = periodo, y = tasa_renovacion, group = 1)) +
  geom_line(color = "steelblue", linewidth = 1.5) +
  geom_point(size = 3) +
  labs(title = "Renovación de Élite Política en México",
       subtitle = "Porcentaje de nuevos políticos por periodo electoral",
       x = "Periodo electoral",
       y = "% de renovación",
       caption = "Fuente: Análisis de datos 2000-2025") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

### Regresión Lineal

#Obtener nuevos políticos
politicos <- politicos %>%
  arrange(nombre, anio_inicio) %>%
  group_by(nombre) %>%
  mutate(nuevo = ifelse(row_number() == 1, 1, 0)) %>%
  ungroup()

politicos <- politicos %>%
  mutate(partido_reducido = case_when(
    partido %in% c("PRI", "PAN", "PRD", "MORENA", "PT", "MC", "PVEM") ~ partido,
    TRUE ~ "Otros"
  ))

politicos$partido_reducido <- relevel(as.factor(politicos$partido_reducido), ref = "PRI")


#Aplicar regresión lineal
modelo_renovacion <- glmer(
  nuevo ~ genero + partido_reducido + cargo + (1 | estado) + (1 | anio_inicio),
  data = politicos,
  family = binomial,
  control = glmerControl(optimizer = "bobyqa")
)

# Resultado ordenado y claro
summary(modelo_renovacion)
  
# Versión bonita para exportar
tabla_renovacion <- tidy(modelo_renovacion, effects = "fixed", conf.int = TRUE, exponentiate = TRUE)
print(tabla_renovacion)

tabla_modelo <- tbl_regression(
  modelo_renovacion,
  exponentiate = TRUE  # para mostrar odds ratios (exp(coef))
) %>%
  bold_labels() %>%
  add_significance_stars() %>%
  modify_header(label = "**Variable**", estimate = "**OR**", 
                ci = "**95% CI**", p.value = "**p-valor**")

as_flex_table(tabla_modelo) %>%
  save_as_docx(path = "tabla_modelo_renovacion.docx")

  

