# Procesamiento y transformación de datos CENVI

library(tidyverse)
library(readxl)

# ===== CODIFICACIÓN DE RESPUESTAS =====

#' Codificar respuestas de letras (A-D) a números (3-0)
#'
#' @param df Data frame con respuestas crudas
#' @param item_columns Nombres de columnas con items
#' @param escala Lista de codificación (A=3, B=2, C=1, D=0)
#'
#' @return Data frame con respuestas codificadas
encode_responses <- function(df, item_columns, escala = cenvi_config$escala_codificacion) {
  df_encoded <- df %>%
    mutate(across(
      all_of(item_columns),
      ~ case_when(
        . == "A" ~ escala$A,
        . == "B" ~ escala$B,
        . == "C" ~ escala$C,
        . == "D" ~ escala$D,
        is.na(.) ~ NA_real_,
        TRUE ~ NA_real_
      )
    ))
  
  return(df_encoded)
}

# ===== TRANSFORMACIÓN DE DATOS =====

#' Transformar datos crudos a formato procesado
#'
#' @param file_path Ruta al archivo Excel o CSV
#' @param file_type Tipo de archivo ("xlsx" o "csv")
#'
#' @return Lista con datos procesados y metadatos
load_and_process_data <- function(file_path, file_type = "xlsx") {
  # Cargar datos
  if (file_type == "xlsx") {
    raw_data <- read_excel(file_path)
  } else if (file_type == "csv") {
    raw_data <- read.csv(file_path, encoding = "UTF-8")
  } else {
    stop("Formato de archivo no soportado. Use 'xlsx' o 'csv'.")
  }
  
  # Crear copia para procesamiento
  df <- raw_data
  
  # Identificar columnas de respuesta (items)
  item_mapping <- create_item_dimension_map()
  item_columns <- item_mapping$item
  
  # Verificar que todas las columnas de items existan
  missing_items <- setdiff(item_columns, names(df))
  if (length(missing_items) > 0) {
    stop(paste("Columnas faltantes:", paste(missing_items, collapse = ", ")))
  }
  
  # Codificar respuestas
  df_encoded <- encode_responses(df, item_columns)
  
  # Agregar columnas de control de calidad
  df_encoded <- df_encoded %>%
    mutate(
      ID = if_else(
        "ID" %in% names(df),
        as.character(df$ID),
        as.character(row_number())
      ),
      n_missing = rowSums(is.na(select(., all_of(item_columns)))),
      pct_missing = (n_missing / length(item_columns)) * 100,
      response_time = if_else(
        "response_time" %in% names(df),
        as.numeric(df$response_time),
        NA_real_
      )
    ) %>%
    select(ID, n_missing, pct_missing, response_time, all_of(item_columns), everything())
  
  # Retornar lista con datos y metadatos
  return(list(
    data = df_encoded,
    n_participants = nrow(df_encoded),
    n_items = length(item_columns),
    item_columns = item_columns,
    item_mapping = item_mapping,
    raw_data = raw_data
  ))
}

# ===== IMPUTACIÓN DE VALORES FALTANTES =====

#' Imputar valores faltantes usando media de dimensión
#'
#' @param df Data frame con valores faltantes
#' @param item_mapping Mapeo de items a dimensiones
#' @param threshold Umbral de omisiones permitidas (%)
#'
#' @return Data frame con valores imputados
impute_missing_values <- function(df, item_mapping, threshold = 10) {
  df_imputed <- df
  
  # Para cada fila (participante)
  for (i in seq_len(nrow(df_imputed))) {
    row_missing_pct <- df_imputed$pct_missing[i]
    
    # Si el porcentaje de omisiones está dentro del umbral, imputar
    if (row_missing_pct <= threshold) {
      # Por cada dimensión
      for (dim_name in unique(item_mapping$dimension)) {
        dim_items <- item_mapping %>%
          filter(dimension == dim_name) %>%
          pull(item)
        
        # Calcular media de la dimensión (excluyendo NAs)
        dim_values <- df_imputed[i, dim_items]
        dim_mean <- mean(as.numeric(dim_values), na.rm = TRUE)
        
        # Si hay NAs en esta dimensión, imputar con la media
        if (any(is.na(dim_values))) {
          df_imputed[i, names(dim_values)[is.na(dim_values)]] <- dim_mean
        }
      }
    }
  }
  
  return(df_imputed)
}