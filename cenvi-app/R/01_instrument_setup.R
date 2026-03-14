# Configuración del instrumento CENVI
# Define la estructura completa del cuestionario

# ===== CONFIGURACIÓN DEL INSTRUMENTO CENVI =====

cenvi_config <- list(
  # Factor 1: Tipos de Violencia Escolar (TVE)
  tipos_violencia = list(
    nombre_factor = "Tipos de Violencia Escolar",
    abreviatura = "TVE",
    interpretacion_inversa = FALSE,
    dimensiones = list(
      violencia_verbal = list(
        nombre = "Violencia Verbal",
        items = c("VV_1", "VV_2", "VV_3", "VV_4"),
        n_items = 4
      ),
      violencia_fisica = list(
        nombre = "Violencia Física-Conductual",
        items = c("VF_1", "VF_2", "VF_3", "VF_4", "VF_5"),
        n_items = 5
      ),
      violencia_social = list(
        nombre = "Violencia Social de Exclusión",
        items = c("VSE_1", "VSE_2", "VSE_3", "VSE_4"),
        n_items = 4
      ),
      violencia_tecnologica = list(
        nombre = "Violencia por Medios Tecnológicos",
        items = c("VMT_1", "VMT_2", "VMT_3"),
        n_items = 3
      ),
      violencia_profesor = list(
        nombre = "Violencia Profesor-Estudiante",
        items = c("VPE_1", "VPE_2", "VPE_3", "VPE_4"),
        n_items = 4
      )
    )
  ),
  
  # Factor 2: Gestión de la Convivencia (GC)
  gestion_convivencia = list(
    nombre_factor = "Gestión de la Convivencia",
    abreviatura = "GC",
    interpretacion_inversa = TRUE,
    dimensiones = list(
      formacion_no_violencia = list(
        nombre = "Formación para la No Violencia",
        items = c("FNV_1", "FNV_2", "FNV_3", "FNV_4"),
        n_items = 4
      ),
      gestion_no_violencia = list(
        nombre = "Gestión para la No Violencia",
        items = c("GNV_1", "GNV_2", "GNV_3", "GNV_4", "GNV_5"),
        n_items = 5
      ),
      participacion = list(
        nombre = "Participación",
        items = c("P_1", "P_2", "P_3", "P_4"),
        n_items = 4
      )
    )
  ),
  
  # Escala de codificación
  escala_codificacion = list(
    A = 3,  # Siempre
    B = 2,  # Frecuentemente
    C = 1,  # Pocas veces
    D = 0   # Nunca
  ),
  
  # Rangos de interpretación
  rangos_interpretacion = list(
    # Para Tipos de Violencia Escolar
    tipos_violencia = list(
      list(rango = c(0, 0.75), interpretacion = "Muy baja presencia de violencia"),
      list(rango = c(0.76, 1.50), interpretacion = "Baja presencia de violencia"),
      list(rango = c(1.51, 2.25), interpretacion = "Presencia moderada de violencia"),
      list(rango = c(2.26, 3.00), interpretacion = "Alta presencia de violencia")
    ),
    # Para Gestión de la Convivencia
    gestion_convivencia = list(
      list(rango = c(0, 0.75), interpretacion = "Gestión muy deficiente"),
      list(rango = c(0.76, 1.50), interpretacion = "Gestión insuficiente"),
      list(rango = c(1.51, 2.25), interpretacion = "Gestión adecuada"),
      list(rango = c(2.26, 3.00), interpretacion = "Gestión altamente favorable")
    )
  ),
  
  # Criterios de calidad
  criterios_calidad = list(
    max_missing_percentage = 10,  # 10% máximo de omisiones
    min_response_time = 10,        # 10 minutos mínimo
    patrones_sospechosos = list(
      todos_ceros = TRUE,
      todos_max = TRUE
    )
  )
)

# ===== FUNCIONES AUXILIARES =====

# Obtener todos los items del instrumento
get_all_items <- function() {
  items <- c()
  for (factor in names(cenvi_config)[1:2]) {
    for (dim in names(cenvi_config[[factor]]$dimensiones)) {
      items <- c(items, cenvi_config[[factor]]$dimensiones[[dim]]$items)
    }
  }
  return(items)
}

# Obtener estructura de factor
get_factor_structure <- function(factor_name) {
  if (factor_name == "tipos_violencia") {
    return(cenvi_config$tipos_violencia$dimensiones)
  } else if (factor_name == "gestion_convivencia") {
    return(cenvi_config$gestion_convivencia$dimensiones)
  }
}

# Crear mapping de items a dimensión
create_item_dimension_map <- function() {
  map <- data.frame(
    item = character(),
    factor = character(),
    dimension = character(),
    stringsAsFactors = FALSE
  )
  
  for (factor in names(cenvi_config)[1:2]) {
    for (dim in names(cenvi_config[[factor]]$dimensiones)) {
      items_dim <- cenvi_config[[factor]]$dimensiones[[dim]]$items
      for (item in items_dim) {
        map <- rbind(map, data.frame(
          item = item,
          factor = factor,
          dimension = dim,
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  return(map)
}