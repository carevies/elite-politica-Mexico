##### Análisis de chapulineo

rm(list = ls())

library(dplyr)
library(purrr)
library(tidyr)
library(tibble)
library(stringr)
library(stringi)
library(ggplot2)
library(ggalluvial)
library(gtsummary)
library(flextable)
library(nnet)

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

# Haccer una columna para cada año
elite_expandida <- politicos %>%
  mutate(anio_inicio = as.numeric(anio_inicio),
         anio_fin = as.numeric(anio_fin)) %>%
  rowwise() %>%
  mutate(anios_en_funcion = list(seq(anio_inicio, anio_fin))) %>%
  unnest(anios_en_funcion) %>%
  ungroup() %>%
  rename(anio = anios_en_funcion)

### Chapulines por partido

# Detectar cambios de partido por persona
chapulines_partido <- elite_expandida %>%
  arrange(nombre, anio) %>%
  group_by(nombre) %>%
  mutate(partido_anterior = lag(partido),
         cambio_partido = partido != partido_anterior & !is.na(partido_anterior)) %>%
  summarise(chapulineo = any(cambio_partido, na.rm = TRUE), .groups = "drop")

# Calcular el porcentaje de chapulines
porcentaje_chapulines_partido <- chapulines_partido %>%
  summarise(
    total = n(),
    chapulines = sum(chapulineo),
    porcentaje = round(100 * chapulines / total, 2)
  )

### Chapulines por cargo
chapulines_por_cargo <- elite_expandida %>%
  group_by(nombre) %>%
  summarise(
    n_cargos_distintos = n_distinct(cargo, na.rm = TRUE),
    chapulineo = n_cargos_distintos > 1,
    .groups = "drop"
  )

# Calcular el porcentaje
porcentaje_chapulines_cargo <- chapulines_por_cargo %>%
  summarise(
    total = n(),
    chapulines = sum(chapulineo),
    porcentaje = round(100 * chapulines / total, 2)
  )

### Chapulines por partido y cargo
chapulines_combinado <- elite_expandida %>%
  arrange(nombre, anio) %>%
  group_by(nombre) %>%
  mutate(
    partido_anterior = lag(partido),
    cambio_partido = partido != partido_anterior & !is.na(partido_anterior)
  ) %>%
  summarise(
    cambio_partido = any(cambio_partido, na.rm = TRUE),
    cambio_puesto = n_distinct(cargo, na.rm = TRUE) > 1,
    chapulineo_total = cambio_partido | cambio_puesto,
    .groups = "drop"
  )

# Porcentaje total de chapulines
porcentaje_chapulines_total <- chapulines_combinado %>%
  summarise(
    total = n(),
    chapulines = sum(chapulineo_total),
    porcentaje = round(100 * chapulines / total, 2)
  )


### Diagrama de Sankey

### SOLO CON SUPERVIVIENCIAS DE 24 AÑOS
# Estandarizar nombres
politicos_sankey <- politicos %>%
  mutate(
    partido = toupper(partido),
    nombre = tolower(nombre)
  )

# Obtener partido en 2000 y en 2024 (solo si estuvieron activos esos años)
politicos_2000 <- politicos_sankey %>%
  filter(anio_inicio <= 2000 & anio_fin >= 2000) %>%
  group_by(nombre) %>%
  slice_min(anio_inicio, with_ties = FALSE) %>%
  select(nombre, partido_2000 = partido)

politicos_2024 <- politicos_sankey %>%
  filter(anio_inicio <= 2024 & anio_fin >= 2024) %>%
  group_by(nombre) %>%
  slice_max(anio_inicio, with_ties = FALSE) %>%
  select(nombre, partido_2024 = partido)

# Unir solo a quienes tienen ambos extremos
cambios_partido <- inner_join(politicos_2000, politicos_2024, by = "nombre") %>%
  filter(!is.na(partido_2000), !is.na(partido_2024)) %>%
  filter(partido_2000 != "" & partido_2024 != "")

# Contar flujos
flujos_corregidos <- cambios_partido %>%
  count(partido_2000, partido_2024) %>%
  rename(source = partido_2000, target = partido_2024, value = n)

# Crear gráfico Sankey
ggplot(flujos_corregidos,
       aes(axis1 = source, axis2 = target, y = value)) +
  geom_alluvium(aes(fill = source), width = 1/12, alpha = 0.5) +
  geom_stratum(width = 1/12, fill = "gray95", color = "black") +
  geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3.2) +
  scale_x_discrete(limits = c("2000", "2024"), expand = c(.05, .05)) +
  labs(
    y = "Número de personas",
    x = NULL,
    title = NULL,
  ) +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 12),
    axis.text = element_text(size = 10)
  )
  scale_fill_brewer(palette = "Paired") +
  ggtitle("Flujo de partidos entre 2000 y 2024") +
  theme_minimal(base_family = "Times") +
  theme(legend.position = "none")
  
write_xlsx(flujos_corregidos, "flujos_partidos_2000_2024.xlsx")


### POR PERIODOS DE 2000-2012/2013-2025
# Crear variable de periodo
politicos_periodo <- politicos %>%
  mutate(
    partido = toupper(partido),
    partido = case_when(
      partido %in% c("INDEPENDIENTE", "SG", "SP") ~ "SP",
      partido == "CONVERGENCIA" ~ "MC",
      TRUE ~ partido
    ),
    nombre = tolower(nombre),
    periodo = case_when(
      anio_inicio <= 2012 ~ "2000–2012",
      anio_inicio > 2012  ~ "2013–2025"
    )
  ) %>%
  group_by(nombre, periodo) %>%
  arrange(anio_inicio) %>%
  summarise(partido = first(partido), .groups = "drop") %>%
  pivot_wider(names_from = periodo, values_from = partido) %>%
  filter(!is.na(`2000–2012`) & !is.na(`2013–2025`))

# Contar flujos
flujos <- politicos_periodo %>%
  count(`2000–2012`, `2013–2025`) %>%
  rename(source = `2000–2012`, target = `2013–2025`, value = n)

# Orden explícito para cada eje
orden_source <- c("MC", "PAN", "MORENA", "PRD", "SP", "PRI", "PT", "PVEM")
orden_target <- c("MC", "MORENA", "PES", "PAN", "PRD", "PRI", "PT", "PVEM", "SP")

# Reordenar factores en el dataframe
flujos <- flujos %>%
  mutate(
    source = factor(source, levels = orden_source),
    target = factor(target, levels = orden_target)
  )

# Sankey con ggalluvial
ggplot(flujos, aes(axis1 = source, axis2 = target, y = value)) +
  geom_alluvium(aes(fill = source), width = 0.1) +
  geom_stratum(width = 0.1, fill = "gray95", color = "black") +
  geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3, family = "Times New Roman") +
  scale_x_discrete(limits = c("2000", "2025"), expand = c(.1, .1)) +
  labs(
    y = "Número de personas",
    x = NULL,
    title = NULL,
  ) +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 12),
    axis.text = element_text(size = 10)
  )

write_xlsx(flujos, "flujos_2000-2012_2013-2024.xlsx")

#### Estadística

#Simplificar dataset
politicos <- politicos %>%
  mutate(
    partido = case_when(
      partido %in% c("SP", "SG", "Independiente") ~ "SP",
      partido == "Convergencia" ~ "MC",
      partido %in% c("PES", "NA", "PSD", "PSN", "Nueva Alianza") ~ "OTROS",
      TRUE ~ partido
    )
  )

# Ordenar cronológicamente y detectar cambios de partido
politicos <- politicos %>%
  arrange(nombre, anio_inicio) %>%
  group_by(nombre) %>%
  mutate(partido_anterior = lag(partido),
         cambio_partido = partido != partido_anterior & !is.na(partido_anterior)) %>%
  ungroup()

# Tabla de transiciones
transiciones <- politicos %>%
  filter(cambio_partido == TRUE) %>%
  count(partido_anterior, partido, name = "n") %>%
  arrange(desc(n))

# Graficar
ggplot(transiciones, aes(x = partido_anterior, y = partido, fill = n)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "red") +
  theme_minimal() +
  labs(title = "Transfuguismo entre partidos", x = "Partido de origen", y = "Partido de destino")

#Chi-cuadrada
cambios <- politicos %>%
  filter(cambio_partido == TRUE) %>%
  mutate(partido_anterior = factor(partido_anterior),
         partido = factor(partido))

tabla_trans <- table(cambios$partido_anterior, cambios$partido)
prop.table(tabla_trans, margin = 1) # proporciones por fila

chisq.test(tabla_trans) 

# Tabla de frecuencia cruda
tabla_cruda <- table(cambios$partido_anterior, cambios$partido)

# Proporciones por fila (partido de origen)
tabla_prop <- prop.table(tabla_cruda, margin = 1)

# Convertir a data.frame para formato ancho
tabla_df <- as.data.frame(tabla_prop) %>%
  rename(
    origen = Var1,
    destino = Var2,
    proporción = Freq
  ) %>%
  mutate(proporción = round(proporción, 3)) %>%
  pivot_wider(
    names_from = destino,
    values_from = proporción,
    values_fill = 0
  )

# Convertir a flextable
tabla_ft <- flextable(tabla_df)

# Exportar a Word
doc <- read_docx() %>%
  body_add_par("Tabla cruzada: Proporción de cambios de partido", style = "heading 2") %>%
  body_add_flextable(tabla_ft)

print(doc, target = "tabla_cruzada_transfuguismo.docx")


### NO FUNCIONA - ERRORES DE ESTIMACIÓN
#Modelo de regresión multinomial

# Estandarizar y ordenar
politicos_chapulines <- politicos %>%
  mutate(
    partido = toupper(trimws(partido)),
    nombre = tolower(trimws(nombre))
  ) %>%
  filter(!is.na(partido)) %>%
  arrange(nombre, anio_inicio)

# Detectar chapulineo: personas con >1 partido
chapulines <- politicos_chapulines %>%
  group_by(nombre) %>%
  summarise(partidos_distintos = n_distinct(partido)) %>%
  filter(partidos_distintos > 1)

# Obtener primer y último partido para cada chapulín
cambios_partido <- politicos_chapulines %>%
  semi_join(chapulines, by = "nombre") %>%
  group_by(nombre) %>%
  summarise(
    partido_origen = first(partido),
    partido_destino = last(partido),
    .groups = "drop"
  ) %>%
  filter(partido_origen != partido_destino) %>%
  mutate(
    partido_origen = factor(partido_origen),
    partido_destino = relevel(factor(partido_destino), ref = "PRI")  # PRI como base
  )

# Ajustar modelo multinomial
modelo_chapulineo <- multinom(partido_origen ~ partido_destino, data = cambios_partido)

# Mostrar resumen
summary(modelo_chapulineo)
