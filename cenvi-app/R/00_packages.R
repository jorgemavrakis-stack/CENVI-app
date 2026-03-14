# Instalación y carga de paquetes requeridos

# Vector de paquetes necesarios
required_packages <- c(
  "shiny",
  "shinydashboard",
  "tidyverse",
  "readxl",
  "writexl",
  "ggplot2",
  "psych",
  "DT",
  "rmarkdown",
  "knitr",
  "glue"
)

# Función para instalar y cargar paquetes
install_and_load <- function(packages) {
  for (pkg in packages) {
    # Verificar si está instalado
    if (!require(pkg, character.only = TRUE)) {
      # Si no está instalado, instalarlo
      install.packages(pkg, dependencies = TRUE)
      # Cargar el paquete
      library(pkg, character.only = TRUE)
    }
  }
}

# Ejecutar función
install_and_load(required_packages)

cat("✓ Todos los paquetes están cargados correctamente\n")