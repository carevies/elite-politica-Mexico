##### Análisis de permanencia

rm(list = ls())

library(stringi)
library(dplyr)
library(stringr)
library(readxl)
library(survival)
library(survminer)
library(gtsummary)
library(flextable)
library(writexl) 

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
# Obtener permanencia de cada invidiuo
permanencia_individuos <- politicos %>%
  mutate(
    duracion = anio_fin - anio_inicio + 1  
  ) %>%
  group_by(nombre) %>%
  summarise(
    anios_en_funcion = sum(duracion, na.rm = TRUE),
    num_cargos = n(),
    partido_principal = first(partido),    
    estado_principal = first(estado),
    genero = first(genero)
  ) %>%
  ungroup()

#Gráfica caja
ggplot(permanencia_individuos, aes(x = "", y = anios_en_funcion)) +
  geom_boxplot(fill = "gray80", color = "gray40", width = 0.4) +
  coord_flip() +  # Para hacerla horizontal
  labs(
    title = "Duración en cargos públicos* en México\n2000–2025 ",
    y = "Años",
    x = NULL,
    caption = "*Nota: Diputaciones, Senadurías y Gobernaturas."
  ) +
  theme_minimal(base_family = "Times") +
  theme(
    text = element_text(size = 12, color = "black"),
    axis.text.x = element_text(color = "black"),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.caption = element_text(hjust = 0)
  )

write_xlsx(permanencia_individuos, "datos_permanencia_politicos.xlsx")

# Obtener permanencia de cada partido
promedio_partido <- permanencia_individuos %>%
  group_by(partido_principal) %>%
  summarise(promedio_anios = mean(anios_en_funcion, na.rm = TRUE)) %>%
  arrange(desc(promedio_anios))

# Obtener permanencia por estado
promedio_estado <- permanencia_individuos %>%
  group_by(estado_principal) %>%
  summarise(promedio_anios = mean(anios_en_funcion, na.rm = TRUE)) %>%
  arrange(desc(promedio_anios))

# Obtener permanencia por género
promedio_genero <- permanencia_individuos %>%
  group_by(genero) %>%
  summarise(promedio_anios = mean(anios_en_funcion, na.rm = TRUE)) %>%
  arrange(desc(promedio_anios))


### Análisis de superviviencia

#Obtener transfugismo
politicos <- politicos %>%
  mutate(
    partido = toupper(trimws(partido)),  # estandarizar
    nombre = tolower(trimws(nombre))
  ) %>%
  arrange(nombre, anio_inicio)

# Para cada persona, detectar si cambia de partido en algún momento
chapulineo_por_persona <- politicos %>%
  group_by(nombre) %>%
  summarise(
    partidos_distintos = n_distinct(partido[!is.na(partido)]),
    chapulineo = partidos_distintos > 1
  ) %>%
  ungroup()

# Dataset para analisis de supervivencia
politicos_supervivencia <- politicos %>%
  group_by(nombre) %>%
  summarise(
    anio_inicio = min(anio_inicio, na.rm = TRUE),
    anio_fin = max(anio_fin, na.rm = TRUE),
    duracion = anio_fin - anio_inicio + 1,
    evento = ifelse(anio_fin < 2025, 1, 0),
    genero = first(genero),
    partido = first(partido),
    cargo = first(cargo)
  ) %>%
  ungroup()

# Agregar el chapulineo
politicos_supervivencia <- politicos_supervivencia %>%
  left_join(chapulineo_por_persona, by = "nombre")

# Colocar primero al PRI
politicos_supervivencia$partido <- relevel(as.factor(politicos_supervivencia$partido), ref = "PRI")

# Crear el objeto de supervivencia
surv_obj <- Surv(time = politicos_supervivencia$duracion, event = politicos_supervivencia$evento)

# Modelo de Cox
modelo_cox <- coxph(surv_obj ~ chapulineo + genero + partido + cargo, data = politicos_supervivencia)
summary(modelo_cox)

ggsurvplot(survfit(surv_obj ~ 1, data = politicos_supervivencia),
           conf.int = TRUE, title = "Supervivencia política total")

# Exportar resultados
tabla <- tbl_regression(modelo_cox, exponentiate = TRUE)

as_flex_table(tabla) %>%
  flextable::save_as_docx(path = "modelo_cox_resultados.docx")


# Extraer datos para gráfico
fit_grafica <- survfit(surv_obj ~ 1, data = politicos_supervivencia)

# Extraer los datos del resumen del objeto 'survfit'
datos_grafica <- data.frame(
  tiempo = summary(fit_grafica)$time,
  prob_supervivencia = summary(fit_grafica)$surv,
  limite_inferior_CI = summary(fit_grafica)$lower,
  limite_superior_CI = summary(fit_grafica)$upper,
  n_en_riesgo = summary(fit_grafica)$n.risk
)

# Exportar a Excel
write_xlsx(datos_grafica, path = "datos_para_grafica_supervivencia.xlsx")
