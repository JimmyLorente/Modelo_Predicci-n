# Comprueba si las librerías están instaladas 
if(!require("mlr3verse")) install.packages("mlr3verse")
if(!require("data.table")) install.packages("data.table")
if(!require("mlr3viz")) install.packages("mlr3viz")

# Carga las librerías en la sesión actual de R
library(mlr3verse)
library(data.table)
library(mlr3)
library(mlr3viz)


# 1. Establecer el directorio de trabajo
setwd("C:/Users/USER/Desktop/universidad/datos")

# Ahora R sabe exactamente dónde buscar este archivo
datos <- read.csv2(file = "Datos_Diabeticos_Limpios.csv")

# Convertir columnas que puedan ser leídas como texto a numérico
cols_a_convertir <- c("HBA1C", "TALLA", "IMC")
for(col in cols_a_convertir){
  datos[[col]] <- as.numeric(gsub(",", ".", datos[[col]]))
}

# La variable objetivo 'APF_DE_DM' debe ser un factor para tareas de clasificación
datos$APF_DE_DM <- factor(datos$APF_DE_DM, levels = c(0, 1), labels = c("No_Diabetes", "Diabetes"))


# --------------------------------------------------------------------------
# PASO 3: CREAR LA "TAREA" DE CLASIFICACIÓN
# --------------------------------------------------------------------------
task_diabetes <- TaskClassif$new(
  id = "PrediccionDiabetes",
  backend = datos,
  target = "APF_DE_DM"
)

# 1. Mostrar información general de la tarea
cat("--- 1. Información General de la Tarea ---\n")
print(task_diabetes)
cat("\n")


# 2. Mostrar los roles asignados automáticamente
cat("--- 2. Roles Principales Asignados por mlr3 ---\n")
cat("Variable Objetivo (Target):\n")
print(task_diabetes$target_names)

cat("\nVariables Predictoras (Features):\n")
print(task_diabetes$feature_names)
cat("\n")


# 3. Contar el número de valores faltantes (NA) por cada variable
cat("--- 3. Conteo de Valores Faltantes (NA) por Variable ---\n")
print(colSums(is.na(task_diabetes$data())))


# --------------------------------------------------------------------------
# PASO : DIVISIÓN EN CONJUNTO DE ENTRENAMIENTO Y PRUEBA (TRAIN/TEST)
# --------------------------------------------------------------------------

# Usamos la función partition() para obtener los índices de las filas para cada conjunto.
# Le indicamos que queremos el 80% de los datos para entrenamiento (train).
# El 20% restante irá automáticamente a prueba (test).
set.seed(123) # ¡Importante! Fija una semilla para que la división sea siempre la misma.
splits <- partition(task_diabetes, ratio = 0.8)

# `splits` ahora contiene los números de fila para cada conjunto
# splits$train  <-- filas para entrenar
# splits$test   <-- filas para probar

cat("--- División de Datos Realizada ---\n")
cat(paste("Número de observaciones para entrenar (train):", length(splits$train), "\n"))
cat(paste("Número de observaciones para probar (test):", length(splits$test), "\n"))

# --------------------------------------------------------------------------
# PASO : CREAR EL PIPELINE DE PREPROCESADO Y EL APRENDIZ
# --------------------------------------------------------------------------

# 1. Definimos nuestro aprendiz (el modelo de regresión logística)
learner_logreg <- lrn("classif.log_reg", predict_type = "prob")

# 2. Creamos el "Pipe Operator" (po) para escalar las variables.
#    Esto centrará los datos (media=0) y los escalará (desviación estándar=1).
po_scaler <- po("scale")

# 3. Unimos el preprocesador y el aprendiz en un solo "Graph" (gráfico).
graph <- po_scaler %>>% learner_logreg

# 4. Convertimos el Graph en un GraphLearner.
pipeline_learner <- GraphLearner$new(graph)

cat("--- Pipeline y Aprendiz creados exitosamente ---\n")
print(pipeline_learner)
cat("\n")

# Genera el gráfico del pipeline
plot(graph)

# --------------------------------------------------------------------------
# PASO : ENTRENAR EL MODELO 
# --------------------------------------------------------------------------

# Definir el Learner
learner_logreg <- lrn("classif.log_reg", predict_type = "prob")
print(learner_logreg)

# Entrenamiento del modelo
learner_logreg$train(task_diabetes, row_ids = splits$train)
cat("--- ¡Modelo entrenado exitosamente! ---\n\n")

# También podemos ver los coeficientes que el modelo aprendió durante el entrenamiento.
print("--- Coeficientes del Modelo Aprendido ---")
print(learner_logreg$model)

# --------------------------------------------------------------------------
# PASO : PREDICCIÓN Y VALIDACIÓN EN EL CONJUNTO DE PRUEBA
# --------------------------------------------------------------------------

# 1. Usamos el learner entrenado para predecir sobre las filas del conjunto de prueba.
prediction_test <- learner_logreg$predict(task_diabetes, row_ids = splits$test)

# 2. Medimos el rendimiento comparando las predicciones con los valores reales.
measures <- msrs(c("classif.acc", "classif.auc", "classif.logloss"))

cat("--- Resultados de la Validación en el Conjunto de Prueba ---\n")
print(prediction_test$score(measures))

# --- Re-evaluando la Regresión Logística con Validación Cruzada ---

# 1. Definimos la estrategia de resampling: Validación Cruzada con 5 pliegues
resampling_strategy <- rsmp("cv", folds = 5)

# 2. Ejecutamos el resample. Esto hará todo el proceso de 5 rondas automáticamente.
learner_logreg_cv <- lrn("classif.log_reg", predict_type = "prob")
resample_result <- resample(
  task = task_diabetes,
  learner = learner_logreg_cv,
  resampling = resampling_strategy
)

# 3. Vemos el rendimiento promedio de las 5 rondas.
cat("--- Resultados con Validación Cruzada (más fiables) ---\n")
print(resample_result$aggregate(measures))

# 4. Metricas Disponibles 

# Convertimos el diccionario de métricas a una tabla para poder verlo y filtrarlo
metrics_table <- as.data.table(mlr_measures)

# Filtramos la tabla para quedarnos solo con las métricas de tipo "classif"
classification_metrics <- metrics_table[task_type == "classif"]

# Imprimimos la tabla de métricas de clasificación disponibles
print(classification_metrics)

# --------------------------------------------------------------------------
# EVALUACIÓN FINAL DEL MODELO DE REGRESIÓN LOGÍSTICA
# --------------------------------------------------------------------------

# Definimos nuestras métricas y estrategia de resampling
our_measures <- msrs(c("classif.acc", "classif.auc", "classif.logloss"))
resampling_strategy <- rsmp("cv", folds = 5)
learner_logreg_final <- lrn("classif.log_reg", predict_type = "prob")

# FIJAMOS LA SEMILLA para que la división aleatoria de la validación cruzada sea siempre igual
set.seed(123)

# Ejecutamos el resampling
resample_result <- resample(
  task = task_diabetes,
  learner = learner_logreg_final,
  resampling = resampling_strategy
)

# Mostramos el resultado final
cat("--- Resultado Final y Reproducible de la Regresión Logística ---\n")
print(resample_result$aggregate(our_measures))


# --------------------------------------------------------------------------
# OBTENER PREDICCIONES INDIVIDUALES DE LA VALIDACIÓN CRUZADA
# --------------------------------------------------------------------------

# 2. Definimos la tarea, el aprendiz y la estrategia de validación.
task_diabetes <- TaskClassif$new(id = "PrediccionDiabetes", backend = datos, target = "APF_DE_DM")
learner_logreg <- lrn("classif.log_reg", predict_type = "prob")
resampling_strategy <- rsmp("cv", folds = 5)

# 3. Ejecutamos el resampling ASEGURÁNDONOS de guardar los resultados.
#    `store_models = TRUE` es la clave para poder acceder a las predicciones después.
set.seed(123) # Para reproducibilidad
resample_result <- resample(
  task = task_diabetes,
  learner = learner_logreg,
  resampling = resampling_strategy,
  store_models = TRUE # ¡Esto es lo más importante!
)

# 4. Extraemos las predicciones de cada una de las 5 rondas.
#    El objeto `resample_result` contiene una lista con las 5 predicciones.
predicciones_por_pliegue <- resample_result$predictions()

# 5. Unimos todas las predicciones en una única tabla de datos.
lista_de_tablas <- lapply(predicciones_por_pliegue, as.data.table)
predicciones_individuales <- rbindlist(lista_de_tablas)

# ¡Listo! Veamos las primeras filas de nuestra nueva tabla.
cat("--- Predicciones Individuales para cada Observación ---\n")
print(head(predicciones_individuales))

# --------------------------------------------------------------------------
# CALCULAR LOS RESIDUOS 
# --------------------------------------------------------------------------

# 1. Calculamos los residuos para cada predicción.
predicciones_individuales[, residuo := {
  prob_correcta <- ifelse(truth == "Diabetes", prob.Diabetes, prob.No_Diabetes)
  1 - prob_correcta
}]

# 2. Ordenamos la tabla para ver las peores predicciones (con mayor residuo).
peores_predicciones <- predicciones_individuales[order(-residuo)]

cat("--- Las 10 Peores Predicciones del Modelo ---\n")
print(head(peores_predicciones, 10))

# 3. Visualizamos la distribución de los residuos.
library(ggplot2)
ggplot(peores_predicciones, aes(x = residuo)) +
  geom_histogram(bins = 20, fill = "steelblue", alpha = 0.8) +
  labs(title = "Distribución de los Residuos del Modelo",
       x = "Residuo (1 - Probabilidad de la clase correcta)",
       y = "Frecuencia") +
  theme_minimal()

# --- MÉTRICAS FINALES DE LA REGRESIÓN LOGÍSTICA EN EL TEST SET ---

# 1. Cargamos librerías y datos (aseguramos que todo esté listo)
library(mlr3verse)
datos <- read.csv2(file = "Datos_Diabeticos_Limpios.csv")
cols_a_convertir <- c("HBA1C", "TALLA", "IMC")
for(col in cols_a_convertir){
  datos[[col]] <- as.numeric(gsub(",", ".", datos[[col]]))
}
datos$APF_DE_DM <- factor(datos$APF_DE_DM, levels = c(0, 1), labels = c("No_Diabetes", "Diabetes"))

# 2. Creamos la tarea y dividimos en train/test
task_diabetes <- TaskClassif$new(id = "PrediccionDiabetes", backend = datos, target = "APF_DE_DM")
set.seed(123) # Para que la división sea siempre la misma
splits <- partition(task_diabetes, ratio = 0.8)

# 3. Entrenamos el modelo SOLO con los datos de entrenamiento
learner_logreg <- lrn("classif.log_reg", predict_type = "prob")
learner_logreg$train(task_diabetes, row_ids = splits$train)

# 4. Hacemos la predicción en el conjunto de prueba y calculamos las métricas
prediction_test <- learner_logreg$predict(task_diabetes, row_ids = splits$test)
our_measures <- msrs(c("classif.acc", "classif.auc", "classif.logloss"))

cat("--- Rendimiento Final en el Conjunto de Prueba (Regresión Logística) ---\n")
print(prediction_test$score(our_measures))

# --- Generar grafico 

install.packages("precrec")

# 2. Creamos los objetos necesarios (Task, Learner, Resampling).
#    (Asegúrate de tener el objeto 'datos' de los pasos anteriores).
task_diabetes <- TaskClassif$new(id = "PrediccionDiabetes", backend = datos, target = "APF_DE_DM")
learner_logreg <- lrn("classif.log_reg", predict_type = "prob")
resampling_strategy <- rsmp("cv", folds = 5)

# 3. Ejecutamos el resampling con set.seed para reproducibilidad.
#    Guardamos las predicciones para poder dibujar la curva.
set.seed(123)
resample_result <- resample(
  task = task_diabetes,
  learner = learner_logreg,
  resampling = resampling_strategy,
  store_models = TRUE # Necesario para que guarde las predicciones
)

# 4. Generamos el gráfico de la Curva ROC.
#    Simplemente le indicamos a autoplot que el tipo de gráfico es "roc".
autoplot(resample_result, type = "roc")

