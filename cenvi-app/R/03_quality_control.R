# Control de calidad de protocolos CENVI

library(tidyverse)

# ===== EVALUACIÓN DE CALIDAD =====

#' Evaluar calidad de protocolos
#'
#' @param df Data frame procesado
#' @param item_columns Nombres de columnas de items
#' @param criterios Lista de criterios de calidad
#'
#' @return Data frame con evaluación de calidad
evaluate_protocol_quality <- function(df, item_columns, 
                                      criterios = cenvi_config$criterios_calidad) {
  
  quality_assessment <- df %>%
    select(ID, n_missing, pct_missing, response_time, all_of(item_columns)) %>%
    mutate(
      # Criterio 1: Omisiones superiores al 10%
      too_many_missing = pct_missing > criterios$max_missing_percentage,
      
      # Criterio 2: Patrones sospechosos - todos valores iguales
      all_zeros = rowSums(select(., all_of(item_columns)) == 0, na.rm = TRUE) == 
        length(item_columns),
      all_max = rowSums(select(., all_of(item_columns)) == 3, na.rm = TRUE) == 
        length(item_columns),
      pattern_suspicious = all_zeros | all_max,
      
      # Criterio 3: Tiempo de respuesta < 10 minutos
      time_suspicious = if_else(
        is.na(response_time),
        FALSE,
        response_time < criterios$min_response_time
      ),
      
      # Estado general
      is_valid = !too_many_missing & !pattern_suspicious & !time_suspicious,
      
      # Motivo de invalidación (si aplica)
      quality_notes = case_when(
        too_many_missing ~ paste0("Más del ", criterios$max_missing_percentage, "% omisiones"),
        all_zeros ~ "Todos los valores son cero",
        all_max ~ "Todos los valores son máximos",
        time_suspicious ~ "Tiempo de respuesta sospechosamente bajo",
        TRUE ~ "Válido"
      )
    ) %>%
    select(ID, pct_missing, pattern_suspicious, time_suspicious, 
           is_valid, quality_notes)
  
  return(quality_assessment)
}

# ===== REPORTE DE CALIDAD =====

#' Generar reporte de control de calidad
#'
#' @param quality_df Data frame de evaluación de calidad
#'
#' @return Lista con estadísticas de calidad
quality_control_report <- function(quality_df) {
  
  total_protocols <- nrow(quality_df)
  valid_protocols <- sum(quality_df$is_valid)
  invalid_protocols <- total_protocols - valid_protocols
  
  issues <- quality_df %>%
    filter(!is_valid) %>%
    group_by(quality_notes) %>%
    summarise(n_casos = n(), .groups = "drop")
  
  report <- list(
    total_protocolos = total_protocols,
    protocolos_validos = valid_protocols,
    protocolos_invalidos = invalid_protocols,
    tasa_validez = (valid_protocols / total_protocols) * 100,
    problemas_detectados = issues,
    protocolos_sospechosos = quality_df %>% filter(!is_valid)
  )
  
  return(report)
}

# ===== FILTRADO DE DATOS =====

#' Filtrar datos válidos según control de calidad
#'
#' @param df Data frame procesado
#' @param quality_df Data frame de evaluación
#' @param keep_invalid Mantener protocolos inválidos (con marca)
#'
#' @return Data frame filtrado
filter_valid_protocols <- function(df, quality_df, keep_invalid = TRUE) {
  
  # Unir información de calidad
  df_quality <- df %>%
    left_join(quality_df %>% select(ID, is_valid, quality_notes),
              by = "ID")
  
  if (keep_invalid) {
    return(df_quality)
  } else {
    return(df_quality %>% filter(is_valid))
  }
}