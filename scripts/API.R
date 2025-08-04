




library(readxl)
library(httr)
library(jsonlite)
library(dplyr)
library(stringr)

setwd("/Users/carlosvillalobos/Library/CloudStorage/OneDrive-UniversitatdeBarcelona/Documents/Élite política/data")

# Leer Excel con nombres
sen <- read_excel("Sen.xlsx")

# DataFrame para guardar resultados
resultado_genero <- data.frame(nombre = sen$nombre, genero = NA_character_)


# API Groq
api_key <- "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" 
url <- "https://api.groq.com/openai/v1/chat/completions"

# Ambiente para tokens
tokens_usados <- new.env()
tokens_usados$total <- 0

# Función para etiquetar género
enviar_prompt <- function(nombre) {
  if (is.na(nombre) || nombre == "") return(list(genero = NA_character_))
  
  body <- list(
    model = "gemma2-9b-it",
    messages = list(
      list(role = "system", content = "Eres un asistente de análisis de texto"),
      list(role = "user", content = paste0(
        "Analiza el siguiente nombre completo (inicia por apellido) y responde ÚNICAMENTE con un objeto JSON VÁLIDO.\n",
        "No uses comillas triples ni formateo markdown. Solo responde con esto: {\"genero\": \"M\"} o {\"genero\": \"F\"} o {\"genero\": \"NA\"}\n\n",
        "Nombre:\n", nombre
      ))
    ),
    max_tokens = 100
  )
  
  intentos <- 3
  while (intentos > 0) {
    response <- POST(
      url,
      add_headers(Authorization = paste("Bearer", api_key), `Content-Type` = "application/json"),
      body = toJSON(body, auto_unbox = TRUE),
      encode = "json"
    )
    
    print(paste("Código de respuesta:", status_code(response)))
    
    if (tokens_usados$total > 15000) {
      print("Límite de tokens por minuto alcanzado. Esperando 60 segundos...")
      Sys.sleep(60)
      tokens_usados$total <- 0
    }
    
    if (status_code(response) == 429) {
      Sys.sleep(60)
      intentos <- intentos - 1
      next
    }
    
    content_response <- content(response, as = "parsed", encoding = "UTF-8")
    
    if (is.list(content_response) && "choices" %in% names(content_response)) {
      tokens_usados$total <- tokens_usados$total + content_response$usage$total_tokens
      raw_text <- content_response$choices[[1]]$message$content
      
      result <- tryCatch({
        json_extraido <- str_extract(raw_text, "\\{\\s*\"genero\"\\s*:\\s*\"(M|F|NA)\"\\s*\\}")
        if (is.na(json_extraido)) stop("No se encontró JSON válido en la respuesta")
        
        respuesta <- fromJSON(json_extraido)
        
        if (!"genero" %in% names(respuesta)) stop("No se encontró clave 'genero'")
        
        list(genero = as.character(respuesta$genero))
      }, error = function(e) {
        warning(paste("Error al parsear JSON o valor inválido:", e$message))
        list(genero = NA_character_)
      })
      
      return(result)
    }
    
    intentos <- intentos - 1
    Sys.sleep(2)
  }
  
  return(list(genero = NA_character_))
}

# Bucle principal
for (i in seq_len(nrow(sen))) {
  Sys.sleep(2)
  cat("Procesando fila", i, "\n")
  nombre <- as.character(sen$nombre[i])
  respuesta <- enviar_prompt(nombre)
  resultado_genero$genero[i] <- respuesta$genero
  write.csv(cbind(sen[1:i, "nombre"], resultado_genero[1:i, "genero"]),
            "resultado_genero_senadores.csv", row.names = FALSE)
}
