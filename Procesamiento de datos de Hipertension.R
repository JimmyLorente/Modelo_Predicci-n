# ---------------------------------------------------------------
# SCRIPT DE ANÁLISIS Y LIMPIEZA - DATOS DE HIPERTENSIÓN
# ---------------------------------------------------------------

# --- PASO 0: CONFIGURACIÓN INICIAL ---

# 1. Establecer el directorio de trabajo (donde están tus archivos)
setwd("C:/Users/USER/Desktop/universidad/datos")

# 2. Instalar y cargar las librerías necesarias
# (Solo se instalan si no las tienes ya)
if (!require(ggplot2)) install.packages("ggplot2")
if (!require(knitr)) install.packages("knitr")
if (!require(DT)) install.packages("DT")

library(ggplot2)
library(knitr)
library(DT)


# --- PASO 1: CARGA DE DATOS ---

# Cargamos el archivo original UNA SOLA VEZ en un dataframe llamado 'df_hipertension'
df_hipertension <- read.csv2("Datos Hipertension Arterial.csv")


# --- PASO 2: ANÁLISIS DE VALORES AUSENTES (SOBRE DATOS ORIGINALES) ---

# Calculamos el porcentaje de valores NA (ausentes)
valores_na <- colSums(is.na(df_hipertension))
total_filas <- nrow(df_hipertension)
porcentaje_na <- (valores_na / total_filas) * 100

# Creamos una tabla con los resultados
reporte_na <- data.frame(Columna = names(porcentaje_na),
                         Porcentaje_Ausente = porcentaje_na)
reporte_na_filtrado <- reporte_na[reporte_na$Porcentaje_Ausente > 0, ]
reporte_na_filtrado$Porcentaje_Ausente <- round(reporte_na_filtrado$Porcentaje_Ausente, 2)

# Mostramos la tabla interactiva en el "Viewer" de RStudio
print("--- Tabla de Valores Ausentes ---")
datatable(reporte_na_filtrado,
          options = list(pageLength = 5, autoWidth = TRUE, searching = FALSE),
          caption = 'Valores Ausentes en Datos de Hipertensión (Original)',
          rownames = FALSE,
          colnames = c("Variable", "% Ausente"))


# --- PASO 3: LIMPIEZA Y PREPROCESAMIENTO DE DATOS ---

# Imputamos los valores faltantes en la columna LDL con la mediana
median_ldl <- median(df_hipertension$LDL, na.rm = TRUE)
df_hipertension$LDL[is.na(df_hipertension$LDL)] <- median_ldl

# Codificamos la columna SEXO (F=0, M=1)
df_hipertension$SEXO <- ifelse(df_hipertension$SEXO == "F", 0, 1)

# Codificamos APF.DE.HTA (NO=0, SI=1).
df_hipertension$APF.DE.HTA <- ifelse(df_hipertension$APF.DE.HTA == "NO", 0, 1)


# --- PASO 4: VERIFICACIÓN Y GUARDADO ---

# Verificamos el resultado final con un resumen estadístico
print("--- Resumen de la Tabla Limpia ---")
print(summary(df_hipertension))

# Guardamos la tabla ya limpia en un nuevo archivo CSV
write.csv2(df_hipertension, "Datos_Hipertension_Limpios.csv", row.names = FALSE)

print("¡Proceso completado! El archivo 'Datos_Hipertension_Limpios.csv' ha sido guardado.")
