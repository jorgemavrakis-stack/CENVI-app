# Interpretación automática de resultados CENVI

library(tidyverse)

# ===== INTERPRETACIÓN DE MEDIA =====

#' Obtener interpretación basada en media y factor
#'
#' @param media Valor medio
#' @param factor_name Nombre del factor
#'
#' @return Texto de interpretación
get_interpretation <- function(media, factor_name) {
  
  rangos <- cenvi_config$rangos_interpretacion[[factor_name]]
  
  for (rango_info in rangos) {
    if (media >= rango_info$rango[1] && media <= rango_info$rango[2]) {
      return(rango_info$interpretacion)
    }
  }
  
  return("Valor fuera de rango")
}

# ===== AGREGAR INTERPRETACIONES A TABLA =====

#' Agregar columna de interpretación a tabla de resultados
#'
#' @param results_df Data frame con resultados
#'
#' @return Data frame con interpretaciones
add_interpretations <- function(results_df) {
  
  results_df <- results_df %>%
    mutate(
      Nivel_Interpretativo = case_when(
        Factor_Abr == "TVE" ~ get_interpretation(Media, "tipos_violencia"),
        Factor_Abr == "GC" ~ get_interpretation(Media, "gestion_convivencia"),
        TRUE ~ "N/A"
      )
    )
  
  return(results_df)
}

# ===== INTERPRETACIÓN CRUZADA =====

#' Generar interpretación cruzada TVE-GC
#'
#' @param media_tve Media del factor Tipos de Violencia
#' @param media_gc Media del factor Gestión de Convivencia
#'
#' @return Lista con interpretación cruzada
cross_interpretation <- function(media_tve, media_gc) {
  
  # Clasificar niveles
  tve_nivel <- case_when(
    media_tve <= 1.125 ~ "BAJA",
    media_tve > 1.125 ~ "ALTA"
  )
  
  gc_nivel <- case_when(
    media_gc <= 1.125 ~ "BAJA",
    media_gc > 1.125 ~ "ALTA"
  )
  
  # Interpretación cruzada
  interpretation <- case_when(
    tve_nivel == "ALTA" & gc_nivel == "BAJA" ~ list(
      escenario = "RIESGO CRÍTICO INSTITUCIONAL",
      descripcion = "Alta violencia combinada con baja gestión de convivencia. Situación crítica que requiere intervención urgente y multidisciplinaria. Es necesario implementar programas de prevención y convivencia con carácter inmediato.",
      recomendaciones = c(
        "Diagnóstico profundo de las causas de violencia",
        "Implementación de programas de convivencia escolar",
        "Fortalecimiento de la gestión institucional",
        "Seguimiento y evaluación continua"
      )
    ),
    
    tve_nivel == "ALTA" & gc_nivel == "ALTA" ~ list(
      escenario = "TRANSICIÓN INSTITUCIONAL",
      descripcion = "Existe presencia significativa de violencia, pero la institución cuenta con recursos y estrategias de gestión adecuadas. Se trata de una fase de transición donde las medidas están en proceso de implementación.",
      recomendaciones = c(
        "Intensificar las acciones de gestión de convivencia",
        "Consolidar y expandir programas existentes",
        "Involucrar activamente a estudiantes y familias",
        "Monitoreo continuo de indicadores"
      )
    ),
    
    tve_nivel == "BAJA" & gc_nivel == "ALTA" ~ list(
      escenario = "CLIMA ESCOLAR PROTECTOR",
      descripcion = "Baja percepción de violencia combinada con gestión institucional fuerte. La institución ha logrado crear un ambiente seguro y de convivencia positiva. Esta es la situación ideal hacia la cual deben orientarse los esfuerzos.",
      recomendaciones = c(
        "Mantener y fortalecer las políticas actuales",
        "Documentar y compartir buenas prácticas",
        "Capacitación continua de personal",
        "Promoción de cultura de paz"
      )
    ),
    
    tve_nivel == "BAJA" & gc_nivel == "BAJA" ~ list(
      escenario = "INVISIBILIZACIÓN O SUBREGISTRO",
      descripcion = "Baja violencia reportada pero también baja gestión institucional. Puede indicar invisibilización de problemas, falta de percepción de vulnerabilidades o limitaciones en los mecanismos de reportes y monitoreo.",
      recomendaciones = c(
        "Mejorar los sistemas de detección de violencia",
        "Fortalecer la confianza para reporte de incidentes",
        "Implementar protocolos claros de atención",
        "Evaluación de efectividad de canales de denuncia"
      )
    )
  )
  
  return(interpretation)
}

# ===== FUNCIÓN WRAPPER PARA INTERPRETACIÓN COMPLETA =====

#' Generar interpretación completa del análisis
#'
#' @param results_df Data frame con resultados (con interpretaciones por dimensión)
#'
#' @return Lista con interpretación completa
generate_complete_interpretation <- function(results_df) {
  
  # Obtener medias de factores
  media_tve <- results_df %>%
    filter(Factor_Abr == "TVE", Dimension == "FACTOR TOTAL") %>%
    pull(Media)
  
  media_gc <- results_df %>%
    filter(Factor_Abr == "GC", Dimension == "FACTOR TOTAL") %>%
    pull(Media)
  
  # Interpretación cruzada
  cross_int <- cross_interpretation(media_tve, media_gc)
  
  interpretation_summary <- list(
    media_violencia = media_tve,
    media_gestion = media_gc,
    escenario = cross_int$escenario,
    descripcion = cross_int$descripcion,
    recomendaciones = cross_int$recomendaciones
  )
  
  return(interpretation_summary)
}