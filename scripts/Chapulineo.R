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

# Calculamos el porcentaje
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
  scale_fill_brewer(palette = "Paired") +
  ggtitle("Flujo de partidos entre 2000 y 2024") +
  theme_minimal(base_family = "Times") +
  theme(legend.position = "none")


### POR PERIODOS DE 2000-2012/2012-2025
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

# Sankey con ggalluvial
ggplot(flujos,
       aes(axis1 = source, axis2 = target, y = value)) +
  geom_alluvium(aes(fill = source), width = 1/12) +
  geom_stratum(width = 1/12, fill = "gray", color = "black") +
  geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3) +
  scale_x_discrete(limits = c("2000", "2025"), expand = c(.05, .05)) +
  ggtitle("Chapulineo entre partidos (2000–2012 vs 2013–2025)") +
  theme_minimal()


#### Estadística

#Simplificardataset
politicos <- politicos %>%
  mutate(
    partido = case_when(
      partido %in% c("SP", "SG", "Independiente") ~ "SP",
      partido == "Convergencia" ~ "MC",
      partido %in% c("PES", "NA", "PSD", "PSN", "Nueva Alianza") ~ "OTROS",
      TRUE ~ partido
    )
  )

# Ordenamos cronológicamente y detectamos cambios de partido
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

chisq.test(tabla_trans)  # Cuidado: puede tener celdas <5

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

# Convertimos a flextable
tabla_ft <- flextable(tabla_df)

# Exportamos a Word
doc <- read_docx() %>%
  body_add_par("Tabla cruzada: Proporción de cambios de partido", style = "heading 2") %>%
  body_add_flextable(tabla_ft)

print(doc, target = "tabla_cruzada_transfuguismo.docx")





#Modelo de regresión multinomial
library(nnet)
library(dplyr)

# Reasegurar factores
cambios <- cambios %>%
  filter(!is.na(partido_anterior), !is.na(partido)) %>%
  mutate(
    partido = as.factor(partido),
    partido_anterior = as.factor(partido_anterior)
  )

cambios$partido <- relevel(cambios$partido, ref = "PRI")
modelo_multinom <- multinom(partido ~ partido_anterior, data = cambios)
summary(modelo_multinom)

# Extraer coeficientes
coef_multi <- coef(modelo_multi)

# Convertir a tibble para manipulación
library(tidyverse)

tabla_coef <- as_tibble(coef_multi, rownames = "destino") %>%
  pivot_longer(-destino, names_to = "origen", values_to = "coeficiente") %>%
  pivot_wider(names_from = destino, values_from = coeficiente)

tabla_coef_coords <- as_tibble(coef_multi, rownames = "destino") %>%
  pivot_longer(-destino, names_to = "origen", values_to = "coeficiente") %>%
  arrange(origen, destino)




###

library(blme)
library(lme4)

modelo_bayes <- bglmer(
  partido ~ partido_anterior + (1 | estado) + (1 | nombre),
  data = cambios,
  family = binomial,
  fixef.prior = normal()  # prior normal por defecto a los efectos fijos
)

summary(modelo_bayes)









# Estandarizar y ordenar
politicos_chapulines <- politicos %>%
  mutate(
    partido = toupper(trimws(partido)),
    nombre = tolower(trimws(nombre))
  ) %>%
  filter(!is.na(partido)) %>%
  arrange(nombre, anio_inicio)

# 2. Detectar chapulineo: personas con >1 partido
chapulines <- politicos_chapulines %>%
  group_by(nombre) %>%
  summarise(partidos_distintos = n_distinct(partido)) %>%
  filter(partidos_distintos > 1)

# 3. Obtener primer y último partido para cada chapulín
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


tabla_flujo <- cambios_partido %>%
  count(partido_origen, partido_destino) %>%
  pivot_wider(names_from = partido_destino, values_from = n, values_fill = 0)

# Extraer y preparar los coeficientes del modelo
tabla_coef <- tidy(modelo_chapulineo) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    origen = gsub("partido_origen", "", term),
    destino = y.level,
    estimate = round(estimate, 2),
    std.error = round(std.error, 2),
    p_value = 2 * pnorm(-abs(estimate / std.error)),
    signif = ifelse(p_value < 0.05, "*", "")
  ) %>%
  mutate(valor = paste0(estimate, signif)) %>%
  select(destino, origen, valor)

# Convertir a formato tabla (origen en filas, destino en columnas)
matriz_coef <- tabla_coef %>%
  pivot_wider(names_from = destino, values_from = valor) %>%
  arrange(origen) %>%
  rename(`Partido de origen` = origen)

# Mostrar como tabla bonita
gt(matriz_coef) %>%
  tab_header(
    title = "Probabilidad de absorción partidista",
    subtitle = "Coeficientes log-odds de la regresión multinomial (2000–2025)"
  ) %>%
  tab_footnote("* p < 0.05") %>%
  opt_table_font(font = list(gt::google_font("Times New Roman")))

gtsave(gt(matriz_coef), "matriz_absorcion.docx")

