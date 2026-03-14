# Aplicación Shiny CENVI
library(shiny)
library(shinydashboard)
library(tidyverse)
library(readxl)
library(ggplot2)
library(DT)

source("R/01_instrument_setup.R")
source("R/02_data_processing.R")
source("R/03_quality_control.R")
source("R/04_statistics.R")
source("R/05_interpretation.R")
source("R/06_export.R")

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = "CENVI - Análisis de Convivencia Escolar",
    titleWidth = 400
  ),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Inicio", tabName = "inicio", icon = icon("home")),
      menuItem("Carga de Datos", tabName = "carga", icon = icon("upload")),
      menuItem("Análisis", tabName = "analisis", icon = icon("chart-bar")),
      menuItem("Resultados", tabName = "resultados", icon = icon("table")),
      menuItem("Gráficos", tabName = "graficos", icon = icon("chart-line")),
      menuItem("Exportar", tabName = "exportar", icon = icon("download")),
      menuItem("Ayuda", tabName = "ayuda", icon = icon("question"))
    )
  ),
  dashboardBody(
    tabItems(
      tabItem(tabName = "inicio",
        fluidRow(
          box(
            title = "Bienvenida", width = 12, status = "primary",
            h3("Sistema de Análisis CENVI"),
            p("Aplicación para automatizar la corrección, análisis estadístico e interpretación del Cuestionario de Convivencia Escolar para la No Violencia (CENVI)."),
            br(),
            h4("Funcionalidades principales:"),
            tags$ul(
              tags$li("Carga automática de datos desde Excel o CSV"),
              tags$li("Codificación automática de respuestas"),
              tags$li("Cálculos estadísticos por dimensión"),
              tags$li("Control de calidad de protocolos"),
              tags$li("Interpretaciones automáticas"),
              tags$li("Exportación de resultados en múltiples formatos")
            )
          )
        ),
        fluidRow(
          box(
            title = "Instrucciones", width = 12, status = "info",
            h4("Paso 1: Preparar el archivo de datos"),
            p("El archivo debe ser Excel (.xlsx) o CSV con:"),
            tags$ul(
              tags$li("Una fila por participante"),
              tags$li("Columnas con códigos de items (VV_1, VV_2, etc.)"),
              tags$li("Respuestas como letras: A, B, C, D")
            ),
            h4("Paso 2: Cargar el archivo"),
            p("Ir a la pestaña Carga de Datos y seleccionar el archivo"),
            h4("Paso 3: Ejecutar análisis"),
            p("El sistema procesará automáticamente los datos"),
            h4("Paso 4: Revisar resultados y exportar"),
            p("Exportar en Excel o CSV para informes institucionales")
          )
        )
      ),
      tabItem(tabName = "carga",
        fluidRow(
          box(
            title = "Cargador de Datos", width = 12, status = "warning",
            fileInput("file_upload", "Seleccionar archivo (Excel o CSV):",
                      accept = c(".xlsx", ".csv")),
            actionButton("load_btn", "Cargar Archivo", class = "btn-primary"),
            actionButton("clear_btn", "Limpiar", class = "btn-danger"),
            br(), br(),
            textOutput("load_status")
          )
        ),
        fluidRow(
          box(
            title = "Vista Previa de Datos", width = 12,
            DTOutput("data_preview")
          )
        ),
        fluidRow(
          box(
            title = "Estadísticas de Carga", width = 12,
            verbatimTextOutput("load_summary")
          )
        )
      ),
      tabItem(tabName = "analisis",
        fluidRow(
          box(
            title = "Procesamiento de Datos", width = 12, status = "primary",
            actionButton("process_btn", "Ejecutar Análisis", 
                        class = "btn-success", size = "lg"),
            br(), br(),
            textOutput("process_status")
          )
        ),
        fluidRow(
          box(
            title = "Control de Calidad", width = 12, status = "info",
            h4("Resumen de Calidad"),
            verbatimTextOutput("quality_summary")
          )
        ),
        fluidRow(
          box(
            title = "Protocolos Sospechosos", width = 12,
            DTOutput("suspicious_protocols")
          )
        )
      ),
      tabItem(tabName = "resultados",
        fluidRow(
          box(
            title = "Tabla de Resultados", width = 12,
            DTOutput("results_table")
          )
        ),
        fluidRow(
          box(
            title = "Resumen Ejecutivo", width = 12, status = "success",
            h4(textOutput("interpretation_title")),
            textOutput("interpretation_text"),
            br(),
            h4("Recomendaciones:"),
            htmlOutput("recommendations_list")
          )
        )
      ),
      tabItem(tabName = "graficos",
        fluidRow(
          box(
            title = "Gráficos por Factor", width = 12,
            plotOutput("plot_factors", height = 400)
          )
        ),
        fluidRow(
          box(
            title = "Violencia Escolar - Dimensiones", width = 6,
            plotOutput("plot_tve", height = 400)
          ),
          box(
            title = "Gestión de Convivencia - Dimensiones", width = 6,
            plotOutput("plot_gc", height = 400)
          )
        ),
        fluidRow(
          box(
            title = "Interpretación Cruzada", width = 12,
            plotOutput("plot_cross", height = 400)
          )
        )
      ),
      tabItem(tabName = "exportar",
        fluidRow(
          box(
            title = "Opciones de Exportación", width = 12, status = "success",
            h4("Descargar Resultados"),
            downloadButton("download_excel", "Descargar Excel", class = "btn-info"),
            downloadButton("download_csv", "Descargar CSV", class = "btn-primary"),
            br(), br(),
            textOutput("export_status")
          )
        )
      ),
      tabItem(tabName = "ayuda",
        fluidRow(
          box(
            title = "Preguntas Frecuentes", width = 12,
            h4("¿Cuál es el formato correcto del archivo?"),
            p("Debe ser Excel (.xlsx) o CSV. Las columnas deben tener códigos de items como VV_1, VV_2, etc."),
            br(),
            h4("¿Qué sucede con los datos faltantes?"),
            p("Si un protocolo tiene más del 10% de omisiones se marca como inválido."),
            br(),
            h4("¿Cómo se interpretan los resultados?"),
            p("Se utilizan rangos específicos para cada factor."),
            br(),
            h4("¿Puedo exportar los resultados?"),
            p("Sí, puede exportar en Excel o CSV.")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  rv <- reactiveValues(
    raw_data = NULL,
    processed_data = NULL,
    quality_df = NULL,
    results_df = NULL,
    interpretation = NULL
  )
  
  observeEvent(input$load_btn, {
    req(input$file_upload)
    tryCatch({
      file_ext <- tools::file_ext(input$file_upload$name)
      file_type <- if (file_ext == "xlsx") "xlsx" else "csv"
      rv$processed_data <- load_and_process_data(input$file_upload$datapath, file_type = file_type)
      output$load_status <- renderText({
        paste("Archivo cargado:", rv$processed_data$n_participants, "participantes,", rv$processed_data$n_items, "items")
      })
      output$data_preview <- renderDT({head(rv$processed_data$data, 10)})
      output$load_summary <- renderPrint({
        cat("Participantes:", rv$processed_data$n_participants, "
")
        cat("Items:", rv$processed_data$n_items, "
")
      })
    }, error = function(e) {
      output$load_status <- renderText({paste("Error:", e$message)})
    })
  })
  
  observeEvent(input$clear_btn, {
    rv$processed_data <- NULL
    rv$results_df <- NULL
    rv$quality_df <- NULL
    rv$interpretation <- NULL
    output$load_status <- renderText("")
    output$data_preview <- renderDT({NULL})
    output$load_summary <- renderPrint({})
  })
  
  observeEvent(input$process_btn, {
    req(rv$processed_data)
    tryCatch({
      data_imputed <- impute_missing_values(rv$processed_data$data, rv$processed_data$item_mapping, threshold = 10)
      quality_assessment <- evaluate_protocol_quality(data_imputed, rv$processed_data$item_columns)
      rv$quality_df <- quality_assessment
      data_valid <- data_imputed %>% filter(ID %in% (quality_assessment %>% filter(is_valid) %>% pull(ID)))
      results <- generate_results_table(data_valid, rv$processed_data$item_mapping)
      results <- add_interpretations(results)
      rv$results_df <- results
      rv$interpretation <- generate_complete_interpretation(results)
      output$process_status <- renderText({"Análisis completado exitosamente"})
      quality_report <- quality_control_report(quality_assessment)
      output$quality_summary <- renderPrint({
        cat("Total:", quality_report$total_protocolos, "
")
        cat("Válidos:", quality_report$protocolos_validos, "
")
        cat("Tasa:", round(quality_report$tasa_validez, 2), "%
")
      })
      output$suspicious_protocols <- renderDT({quality_assessment %>% filter(!is_valid)})
    }, error = function(e) {
      output$process_status <- renderText({paste("Error:", e$message)})
    })
  })
  
  output$results_table <- renderDT({
    req(rv$results_df)
    rv$results_df %>%
      select(Factor, Dimension, N_Items, Media, Desv_Est, Porcentaje_Max, Nivel_Interpretativo) %>%
      mutate(Media = round(Media, 4), Desv_Est = round(Desv_Est, 4), Porcentaje_Max = round(Porcentaje_Max, 2)) %>%
      datatable(options = list(pageLength = 15, scrollX = TRUE))
  })
  
  output$interpretation_title <- renderText({req(rv$interpretation); paste("Escenario:", rv$interpretation$escenario)})
  output$interpretation_text <- renderText({req(rv$interpretation); rv$interpretation$descripcion})
  output$recommendations_list <- renderUI({req(rv$interpretation); tags$ul(lapply(rv$interpretation$recomendaciones, function(rec) tags$li(rec)))})
  
  output$plot_factors <- renderPlot({
    req(rv$results_df)
    plot_data <- rv$results_df %>% filter(Dimension == "FACTOR TOTAL")
    ggplot(plot_data, aes(x = Factor, y = Media, fill = Factor)) + geom_bar(stat = "identity", color = "black") + 
      geom_hline(yintercept = 1.5, linetype = "dashed", color = "red", size = 1, alpha = 0.7) +
      labs(title = "Medias por Factor", x = "Factor", y = "Media (0-3)") + theme_minimal() + theme(legend.position = "none")
  })
  
  output$plot_tve <- renderPlot({
    req(rv$results_df)
    plot_data <- rv$results_df %>% filter(Factor_Abr == "TVE", Dimension != "FACTOR TOTAL")
    ggplot(plot_data, aes(x = reorder(Dimension, -Media), y = Media, fill = Nivel_Interpretativo)) +
      geom_bar(stat = "identity", color = "black") + coord_flip() + labs(title = "Violencia Escolar", x = "Dimensión", y = "Media", fill = "Interpretación") +
      theme_minimal() + scale_fill_brewer(palette = "Reds")
  })
  
  output$plot_gc <- renderPlot({
    req(rv$results_df)
    plot_data <- rv$results_df %>% filter(Factor_Abr == "GC", Dimension != "FACTOR TOTAL")
    ggplot(plot_data, aes(x = reorder(Dimension, Media), y = Media, fill = Nivel_Interpretativo)) +
      geom_bar(stat = "identity", color = "black") + coord_flip() + labs(title = "Gestión de Convivencia", x = "Dimensión", y = "Media", fill = "Interpretación") +
      theme_minimal() + scale_fill_brewer(palette = "Greens")
  })
  
  output$plot_cross <- renderPlot({
    req(rv$interpretation)
    plot_data <- data.frame(x = rv$interpretation$media_violencia, y = rv$interpretation$media_gestion)
    ggplot(plot_data, aes(x = x, y = y)) + geom_point(size = 10, color = "darkblue", alpha = 0.7) +
      geom_vline(xintercept = 1.5, linetype = "dashed", color = "red", alpha = 0.5) +
      geom_hline(yintercept = 1.5, linetype = "dashed", color = "green", alpha = 0.5) +
      annotate("text", x = 0.5, y = 2.8, label = "RIESGO CRÍTICO", size = 4) +
      annotate("text", x = 2.5, y = 2.8, label = "TRANSICIÓN", size = 4) +
      annotate("text", x = 0.5, y = 0.2, label = "INVISIBILIZACIÓN", size = 4) +
      annotate("text", x = 2.5, y = 0.2, label = "PROTECTOR", size = 4) +
      labs(title = "Interpretación Cruzada", x = "Violencia Escolar", y = "Gestión de Convivencia", subtitle = rv$interpretation$escenario) +
      xlim(0, 3) + ylim(0, 3) + theme_minimal()
  })
  
  output$download_excel <- downloadHandler(
    filename = function() {paste0("resultados_cenvi_", Sys.Date(), ".xlsx")},
    content = function(file) {req(rv$results_df, rv$quality_df, rv$interpretation); export_to_excel(rv$results_df, rv$quality_df, rv$interpretation, file)}
  )
  
  output$download_csv <- downloadHandler(
    filename = function() {paste0("resultados_cenvi_", Sys.Date(), ".csv")},
    content = function(file) {req(rv$results_df); export_to_csv(rv$results_df, file)}
  )
  
  output$export_status <- renderText({"Archivos listos para descargar"})
}

shinyApp(ui, server)
