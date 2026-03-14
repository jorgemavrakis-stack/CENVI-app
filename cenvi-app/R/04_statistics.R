# Cálculos estadísticos por dimensión CENVI

library(tidyverse)
library(psych)

# ===== CÁLCULOS POR DIMENSIÓN =====

#' Calcular estadísticos por dimensión
#'
#' @param df Data frame con datos codificados
#' @param item_mapping Mapeo de items a dimensiones
#' @param factor_name Nombre del factor ("tipos_violencia" o "gestion_convivencia")
#'
#' @return Data frame con estadísticos
calculate_dimension_statistics <- function(df, item_mapping, factor_name) {
  
  # Filtrar items del factor
  factor_items <- item_mapping %>%
    filter(factor == factor_name)
  
  results <- data.frame()
  
  # Por cada dimensión en el factor
  for (dim_name in unique(factor_items$dimension)) {
    
    # Obtener items de la dimensión
    dim_items <- factor_items %>%
      filter(dimension == dim_name) %>%
      pull(item)
    
    # Calcular estadísticos
    dim_data <- df %>%
      select(all_of(dim_items))
    
    # Suma por participante
    sum_scores <- rowSums(dim_data, na.rm = TRUE)
    
    # Media general
    mean_overall <- mean(dim_data, na.rm = TRUE)
    
    # Desviación estándar
    sd_overall <- sd(as.numeric(as.matrix(dim_data)), na.rm = TRUE)
    
    # Máximo posible
    max_possible <- length(dim_items) * 3
    
    # Porcentaje del máximo
    pct_max <- (mean_overall / 3) * 100
    
    # Obtener nombre de dimensión
    dim_full_name <- cenvi_config[[factor_name]]$dimensiones[[dim_name]]$nombre
    
    results <- rbind(results, data.frame(
      Factor = cenvi_config[[factor_name]]$nombre_factor,
      Factor_Abr = cenvi_config[[factor_name]]$abreviatura,
      Dimension = dim_full_name,
      Dimension_Code = dim_name,
      N_Items = length(dim_items),
      Media = mean_overall,
      Desv_Est = sd_overall,
      Porcentaje_Max = pct_max,
      Suma_Total = sum(sum_scores, na.rm = TRUE),
      stringsAsFactors = FALSE
    ))
  }
  
  return(results)
}

# ===== CÁLCULOS GLOBALES POR FACTOR =====

#' Calcular estadísticos globales por factor
#'
#' @param df Data frame con datos codificados
#' @param item_mapping Mapeo de items a dimensiones
#' @param factor_name Nombre del factor
#'
#' @return Data frame con estadísticos globales
calculate_factor_statistics <- function(df, item_mapping, factor_name) {
  
  factor_items <- item_mapping %>%
    filter(factor == factor_name) %>%
    pull(item)
  
  factor_data <- df %>%
    select(all_of(factor_items))
  
  mean_overall <- mean(as.numeric(as.matrix(factor_data)), na.rm = TRUE)
  sd_overall <- sd(as.numeric(as.matrix(factor_data)), na.rm = TRUE)
  pct_max <- (mean_overall / 3) * 100
  
  result <- data.frame(
    Factor = cenvi_config[[factor_name]]$nombre_factor,
    Factor_Abr = cenvi_config[[factor_name]]$abreviatura,
    Dimension = "FACTOR TOTAL",
    N_Items = length(factor_items),
    Media = mean_overall,
    Desv_Est = sd_overall,
    Porcentaje_Max = pct_max,
    stringsAsFactors = FALSE
  )
  
  return(result)
}

# ===== TABLA COMPLETA DE RESULTADOS =====

#' Generar tabla completa de resultados
#'
#' @param df Data frame con datos codificados
#' @param item_mapping Mapeo de items a dimensiones
#'
#' @return Data frame con todos los resultados
generate_results_table <- function(df, item_mapping) {
  
  results <- data.frame()
  
  # Estadísticos para Tipos de Violencia Escolar
  tve_stats <- calculate_dimension_statistics(df, item_mapping, "tipos_violencia")
  tve_factor <- calculate_factor_statistics(df, item_mapping, "tipos_violencia")
  
  # Estadísticos para Gestión de la Convivencia
  gc_stats <- calculate_dimension_statistics(df, item_mapping, "gestion_convivencia")
  gc_factor <- calculate_factor_statistics(df, item_mapping, "gestion_convivencia")
  
  # Combinar resultados
  results <- rbind(tve_stats, tve_factor, gc_stats, gc_factor)
  
  return(results)
}