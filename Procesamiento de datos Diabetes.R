# --------------------------------------------------------------------
# SCRIPT DE ANÁLISIS Y PREPROCESAMIENTO - DATOS DE DIABETES
# (SIN IMPUTACIÓN DE VALORES AUSENTES)
# --------------------------------------------------------------------

# --- PASO 0: CONFIGURACIÓN INICIAL ---

# 1. Establecer el directorio de trabajo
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

# Cargamos el archivo original de diabetes en un dataframe
df_diabetes <- read.csv2("Datos de pacientes diabeticos.csv")


# --- PASO 2: ANÁLISIS DE VALORES AUSENTES (SOBRE DATOS ORIGINALES) ---

# Calculamos el porcentaje de valores NA
valores_na_d <- colSums(is.na(df_diabetes))
total_filas_d <- nrow(df_diabetes)
porcentaje_na_d <- (valores_na_d / total_filas_d) * 100

# Creamos una tabla con los resultados
reporte_na_d <- data.frame(Columna = names(porcentaje_na_d),
                           Porcentaje_Ausente = porcentaje_na_d)
reporte_na_filtrado_d <- reporte_na_d[reporte_na_d$Porcentaje_Ausente > 0, ]
reporte_na_filtrado_d$Porcentaje_Ausente <- round(reporte_na_filtrado_d$Porcentaje_Ausente, 2)

# Mostramos la tabla interactiva en el "Viewer"
print("--- Tabla de Valores Ausentes (Diabetes) ---")
datatable(reporte_na_filtrado_d,
          options = list(pageLength = 5, autoWidth = TRUE, searching = FALSE),
          caption = 'Valores Ausentes en Datos de Diabetes (Original)',
          rownames = FALSE,
          colnames = c("Variable", "% Ausente"))


# --- PASO 3: PREPROCESAMIENTO (SIN IMPUTACIÓN) ---

# 3a. Limpiar los nombres de las columnas
print("Limpiando nombres de columnas...")
nombres_nuevos <- c("SEXO", "EDAD", "GLUCOSA", "HBA1C", "COLESTEROL", 
                    "TAG", "LDL", "PESO", "TALLA", "IMC", "APF_DE_DM")
names(df_diabetes) <- nombres_nuevos

# 3b. Codificar las variables categóricas
print("Codificando variables categóricas...")
df_diabetes$SEXO <- ifelse(df_diabetes$SEXO == "F", 0, 1) # F=0, M=1
df_diabetes$APF_DE_DM <- ifelse(df_diabetes$APF_DE_DM == "NO", 0, 1) # NO=0, SI=1


# --- PASO 4: VERIFICACIÓN FINAL Y GUARDADO ---

# Verificamos el resultado. El resumen mostrará los NAs que no se rellenaron.
print("--- Resumen de la Tabla Procesada (con NAs restantes) ---")
print(summary(df_diabetes))

# Guardamos la tabla preprocesada en un nuevo archivo
write.csv2(df_diabetes, "Datos_Diabeticos_Limpios.csv", row.names = FALSE)

print("¡Proceso completado! El archivo 'Datos_Diabeticos_Procesados_SIN_IMPUTAR.csv' ha sido guardado.")

