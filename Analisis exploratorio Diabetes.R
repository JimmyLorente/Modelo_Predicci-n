# --------------------------------------------------------------------
# SCRIPT COMPLETO - ANÁLISIS EXPLORATORIO DE DATOS (DIABETES)
# --------------------------------------------------------------------

# --- PASO 0: CONFIGURACIÓN INICIAL ---
# Establecer el directorio de trabajo
setwd("C:/Users/USER/Desktop/universidad/datos")

# Cargar todas las librerías necesarias
install.packages("ggplot2")
install.packages("dplyr")
install.packages("tidyr")
install.packages("corrplot")
install.packages("GGally")

library(ggplot2)
library(dplyr)
library(tidyr)
library(corrplot)
library(GGally)


# --- PASO 1: CARGA Y PREPARACIÓN DE DATOS ---
# Cargar el set de datos ya limpio
df_diabetes_limpio <- read.csv2("Datos_Diabeticos_Limpios.csv")

# --- PASO 2: ANÁLISIS DE LA VARIABLE RESPUESTA ---

# Crear la variable objetivo 'DIABETICO' como factor
df_diabetes_limpio$DIABETICO <- ifelse(df_diabetes_limpio$HBA1C >= 6.5, 1, 0)
df_diabetes_limpio$DIABETICO <- factor(df_diabetes_limpio$DIABETICO,
                                       levels = c(0, 1),
                                       labels = c("NO", "SI"))

# Crear la columna con etiquetas para Antecedentes Familiares
df_diabetes_limpio$APF_DE_DM_etiqueta <- factor(df_diabetes_limpio$APF_DE_DM,
                                                levels = c(0, 1),
                                                labels = c("Sin Antecedentes", "Con Antecedentes"))

# Crear el gráfico de barras agrupadas
print(
  ggplot(df_diabetes_limpio, aes(x = APF_DE_DM_etiqueta, fill = DIABETICO)) +
    geom_bar(position = "dodge") +
    labs(
      title = "Conteo de Pacientes por Antecedentes Familiares y Diagnóstico",
      x = "Antecedentes Familiares de Diabetes",
      y = "Número de Pacientes",
      fill = "Diagnóstico"
    ) +
    theme_minimal(base_size = 14)
)

# --- PASO 3: ANÁLISIS DE VARIABLES PREDICTORAS ---

## B. VARIABLES CUANTITATIVAS

print(ggplot(data = df_diabetes_limpio, aes(x = IMC, fill = DIABETICO)) + geom_density(alpha = 0.7) + labs(title = "Distribución del IMC", fill = "Diagnóstico:"))
print(ggplot(data = df_diabetes_limpio, aes(x = GLUCOSA, fill = DIABETICO)) + geom_density(alpha = 0.7) + labs(title = "Distribución de la Glucosa", fill = "Diagnóstico:"))
print(ggplot(data = df_diabetes_limpio, aes(x = EDAD, fill = DIABETICO)) + geom_density(alpha = 0.7) + labs(title = "Distribución de la Edad", fill = "Diagnóstico:"))


## B. VARIABLES CUALITATIVAS
df_diabetes_limpio$SEXO_etiqueta <- factor(df_diabetes_limpio$SEXO, labels = c("Mujer", "Hombre"))
df_diabetes_limpio$APF_DE_DM_etiqueta <- factor(df_diabetes_limpio$APF_DE_DM, labels = c("Sin Antecedentes", "Con Antecedentes"))

print(ggplot(data = df_diabetes_limpio, aes(x = SEXO_etiqueta, fill = DIABETICO)) + geom_bar(position = "fill") + labs(title = "Proporción de Diabetes por Sexo", y = "Proporción") + scale_y_continuous(labels = scales::percent))
print(ggplot(data = df_diabetes_limpio, aes(x = APF_DE_DM_etiqueta, fill = DIABETICO)) + geom_bar(position = "fill") + labs(title = "Proporción por Antecedentes Familiares", y = "Proporción") + scale_y_continuous(labels = scales::percent))



# --- PASO 4: MAPA DE CALOR  ---

# Forzar la conversión de TALLA, IMC y HBA1C a numérico
#    Reemplazamos la coma decimal (,) por un punto (.) y convertimos a número.
df_diabetes_limpio$TALLA <- as.numeric(gsub(",", ".", df_diabetes_limpio$TALLA))
df_diabetes_limpio$IMC <- as.numeric(gsub(",", ".", df_diabetes_limpio$IMC))
df_diabetes_limpio$HBA1C <- as.numeric(gsub(",", ".", df_diabetes_limpio$HBA1C)) 

# Seleccionar únicamente las columnas numéricas
columnas_numericas <- sapply(df_diabetes_limpio, is.numeric)
df_numerico <- df_diabetes_limpio[, columnas_numericas]

# Calcular la matriz de correlación
matriz_cor <- cor(df_numerico, use = "complete.obs")

#Crear el gráfico de correlación (heatmap)
if(!is.null(dev.list())) dev.off()

corrplot(matriz_cor,
         method = "color",
         type = "upper",
         order = "hclust",
         addCoef.col = "black",
         tl.col = "black",
         tl.srt = 45,
         number.cex = 0.7,
         diag = FALSE,
         main = "Matriz de Correlación - Datos de Diabetes",
         mar = c(0,0,1,0))

# --- PASO 5: GRÁFICO PARA VARIABLES NUMÉRICAS (BOXPLOTS) ---

# Asegurar de que las columnas problemáticas son numéricas
#    (Esto evita errores si se leyeron como texto)
df_diabetes_limpio$TALLA <- as.numeric(gsub(",", ".", df_diabetes_limpio$TALLA))
df_diabetes_limpio$IMC <- as.numeric(gsub(",", ".", df_diabetes_limpio$IMC))
df_diabetes_limpio$HBA1C <- as.numeric(gsub(",", ".", df_diabetes_limpio$HBA1C))

# 4. Recrear la variable objetivo como factor
df_diabetes_limpio$DIABETICO <- ifelse(df_diabetes_limpio$HBA1C >= 6.5, 1, 0)
df_diabetes_limpio$DIABETICO <- factor(df_diabetes_limpio$DIABETICO,
                                       levels = c(0, 1),
                                       labels = c("NO", "SI"))


# AHORA EL GRAFICO

df_numerico_largo <- df_diabetes_limpio %>%
  select(DIABETICO, EDAD, GLUCOSA, HBA1C, COLESTEROL, TAG, LDL, PESO, TALLA, IMC) %>%
  pivot_longer(cols = -DIABETICO, names_to = "Variable", values_to = "Valor")

print(
  ggplot(df_numerico_largo, aes(x = DIABETICO, y = Valor, fill = DIABETICO)) +
    geom_boxplot(alpha = 0.8) +
    facet_wrap(~ Variable, scales = "free_y") +
    labs(title = "Distribución de Variables Numéricas por Diagnóstico de Diabetes",
         x = "Diagnóstico de Diabetes",
         y = "Valor de la Variable") +
    theme_minimal() +
    theme(legend.position = "none")
)

# --- PASO 6: CORRELACIÓN POR PARES ---

# Seleccionar un subconjunto de las variables numéricas más importantes
#    (Para que el gráfico no sea demasiado grande y lento)
df_subset <- df_diabetes_limpio[, c("GLUCOSA", "HBA1C", "IMC", "EDAD", "COLESTEROL", "TAG")]

# Crear el gráfico de correlación por pares
print("Generando el gráfico de correlación por pares, por favor espera...")
ggpairs(df_subset,
        title = "Matriz de Correlación por Pares - Datos de Diabetes",
        upper = list(continuous = wrap("cor", size = 4)), # Arriba: valor de la correlación
        lower = list(continuous = wrap("points", alpha = 0.5, size = 1.5)), # Abajo: puntos de dispersión
        diag = list(continuous = wrap("densityDiag", alpha = 0.6)) # Diagonal: distribución de cada variable
)

# --- PASO 7: GRÁFICO DE VIOLÍN ---

# Corregir tipos de datos y crear la variable objetivo
df_diabetes_limpio$TALLA <- as.numeric(gsub(",", ".", df_diabetes_limpio$TALLA))
df_diabetes_limpio$IMC <- as.numeric(gsub(",", ".", df_diabetes_limpio$IMC))
df_diabetes_limpio$HBA1C <- as.numeric(gsub(",", ".", df_diabetes_limpio$HBA1C))
df_diabetes_limpio$DIABETICO <- factor(ifelse(df_diabetes_limpio$HBA1C >= 6.5, "SI", "NO"))

# Preparar los datos: convertir de formato ancho a largo
df_largo <- df_diabetes_limpio %>%
  select(DIABETICO, EDAD, GLUCOSA, HBA1C, COLESTEROL, TAG, LDL, PESO, IMC) %>%
  pivot_longer(
    cols = -DIABETICO,
    names_to = "Variable",
    values_to = "Valor"
  )

# Crear el grid de gráficos de violín
print(
  ggplot(df_largo, aes(x = DIABETICO, y = Valor, fill = DIABETICO)) +
    geom_violin(trim = FALSE, alpha = 0.8) +
    geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA) +
    facet_wrap(~ Variable, scales = "free_y", ncol = 3) +
    labs(
      title = "Distribución de Variables Numéricas por Diagnóstico",
      x = "Diagnóstico de Diabetes",
      y = "Valor de la Variable"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none")
)

