# --- SCRIPT PARA CREAR MODELO DE PREDICCIÓN CON mlr3 ---

# 1. Instalar y cargar el ecosistema de mlr3
#    (mlr3verse instala mlr3 y otros paquetes útiles)
if (!require(mlr3verse)) install.packages("mlr3verse")
if (!require(dplyr)) install.packages("dplyr")
library(mlr3verse)
library(dplyr)

# 2. Cargar y preparar los datos limpios de Diabetes
df_diabetes <- read.csv2("Datos_Diabeticos_Limpios.csv")

# Crear la variable objetivo 'DIABETICO' como factor
df_diabetes$DIABETICO <- factor(ifelse(df_diabetes$HBA1C >= 6.5, "SI", "NO"))

# INGREDIENTE 1: La Tarea de Clasificación
# Le decimos a mlr3 que queremos predecir la columna "DIABETICO"
task_diabetes <- TaskClassif$new(id = "DiabetesPrediction",
                                 backend = df_diabetes,
                                 target = "DIABETICO",
                                 positive = "SI")


# --- INSPECCIONANDO LA TAREA ---

#Imprimir un resumen general de la tarea
#    Muestra el tipo de tarea, observaciones, features, etc.
print("--- Resumen General de la Tarea ---")
print(task_diabetes)

# Ver la información detallada de cada variable (feature)
#    Este es el comando más útil para lo que pides.
print("--- Tipos de Variables (Features) según mlr3 ---")
print(task_diabetes$feature_types)

# Ver solo los nombres de los predictores
print("--- Nombres de los Predictores ---")
print(task_diabetes$feature_names)

# --- DIVISIÓN EN ENTRENAMIENTO Y PRUEBA (80/20) ---
# La función partition nos da los índices de las filas para cada conjunto
set.seed(123) # Usamos una semilla para que la división sea siempre la misma
split <- partition(task_diabetes, ratio = 0.8)
train_set_indices <- split$train
test_set_indices <- split$test

# Crear una columna en el dataframe para identificar cada conjunto
df_diabetes$Conjunto <- NA
df_diabetes$Conjunto[train_set_indices] <- "Entrenamiento (80%)"
df_diabetes$Conjunto[test_set_indices] <- "Prueba (20%)"

# --- Verificación Numérica ---
distribucion <- df_diabetes %>%
  group_by(Conjunto, DIABETICO) %>%
  summarise(Conteo = n(), .groups = 'drop_last') %>%
  mutate(Proporcion = round(Conteo / sum(Conteo) * 100, 1))

print("--- Proporciones de la Variable Respuesta en cada Conjunto ---")
print(distribucion)

# --- VALIDACIÓN  ---

