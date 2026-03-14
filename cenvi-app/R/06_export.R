# Exportación de resultados en múltiples formatos

library(tidyverse)
library(writexl)

# ===== EXPORTACIÓN A EXCEL =====

#' Exportar resultados a Excel
#'
#' @param results_df Data frame con resultados
#' @param quality_df Data frame de control de calidad
#' @param interpretation_summary Resumen de interpretación
#' @param output_path Ruta de salida
#'
#' @return Ruta del archivo creado
export_to_excel <- function(results_df, quality_df, interpretation_summary, 
                            output_path = "resultados_cenvi.xlsx") {
  
  # Preparar hojas
  sheets_list <- list(
    "Resultados" = results_df %>%
      select(Factor, Dimension, N_Items, Media, Desv_Est, 
             Porcentaje_Max, Nivel_Interpretativo) %>%
      mutate(
        Media = round(Media, 4),
        Desv_Est = round(Desv_Est, 4),
        Porcentaje_Max = round(Porcentaje_Max, 2)
      ),
    
    "Control Calidad" = quality_df %>%
      select(ID, pct_missing, pattern_suspicious, time_suspicious, 
             is_valid, quality_notes) %>%
      rename(
        "ID" = ID,
        "% Omisiones" = pct_missing,
        "Patrón Sospechoso" = pattern_suspicious,
        "Tiempo Sospechoso" = time_suspicious,
        "Válido" = is_valid,
        "Notas" = quality_notes
      ),
    
    "Resumen Ejecutivo" = data.frame(
      Concepto = c(
        "Violencia Escolar (Media)",
        "Gestión de Convivencia (Media)",
        "Escenario",
        "Descripción General",
        "Recomendación 1",
        "Recomendación 2",
        "Recomendación 3",
        "Recomendación 4"
      ),
      Valor = c(
        round(interpretation_summary$media_violencia, 4),
        round(interpretation_summary$media_gestion, 4),
        interpretation_summary$escenario,
        interpretation_summary$descripcion,
        interpretation_summary$recomendaciones[1],
        interpretation_summary$recomendaciones[2],
        interpretation_summary$recomendaciones[3],
        interpretation_summary$recomendaciones[4]
      ),
      stringsAsFactors = FALSE
    )
  )
  
  # Escribir archivo Excel
  write_xlsx(sheets_list, path = output_path)
  
  return(output_path)
}

# ===== EXPORTACIÓN A CSV =====

#' Exportar resultados a CSV
#'
#' @param results_df Data frame con resultados
#' @param output_path Ruta de salida
#'
#' @return Ruta del archivo creado
export_to_csv <- function(results_df, output_path = "resultados_cenvi.csv") {
  write.csv(results_df, output_path, row.names = FALSE, fileEncoding = "UTF-8")
  return(output_path)
}