# --- INSTALAR LIBRERÍAS  ---
install.packages("tidyverse") 
install.packages("caret")     
install.packages("xgboost")
install.packages("dplyr")
install.packages("ggplot2")
install.packages("firebase")

# --- CARGAR LIBRERÍAS ---
library(tidyverse)
library(caret)
library(xgboost)
library(dplyr)
library(ggplot2)
library(firebase)

# Establecer el directorio de trabajo
setwd("C:/Users/USER/Desktop/universidad/datos")                


# Cargar el archivo CSV
ruta_archivo <- "Datos_Diabeticos_Limpios.csv"
datos <- read_delim(ruta_archivo, delim = ";")

# Mostrar las primeras filas para verificar
head(datos)

# Creamos la nueva columna 'DIAGNOSTICO' como un factor
datos <- datos %>%
  mutate(DIAGNOSTICO = as.factor(ifelse(HBA1C >= 7.5, "Diabetico", "No_Diabetico")))

# Verificamos cómo quedó la nueva columna y contamos cuántos hay de cada uno
print("--- Conteo de pacientes por diagnóstico ---")
table(datos$DIAGNOSTICO)

print("--- Primeras filas con la nueva columna ---")
head(datos)

# --- DIVIDIR LOS DATOS ---

# Creamos los índices para la partición (70% para entrenamiento)
indices_entrenamiento <- createDataPartition(datos$DIAGNOSTICO, p = 0.7, list = FALSE)

# Creamos el conjunto de entrenamiento
datos_entrenamiento <- datos[indices_entrenamiento, ]

# Creamos el conjunto de prueba
datos_prueba <- datos[-indices_entrenamiento, ]

# Verificamos las dimensiones de los nuevos conjuntos
cat("Dimensiones de datos de entrenamiento:", dim(datos_entrenamiento), "\n")
cat("Dimensiones de datos de prueba:", dim(datos_prueba), "\n")

# Verificamos que la proporción se mantenga en ambos conjuntos
print("--- Proporción en Entrenamiento ---")
table(datos_entrenamiento$DIAGNOSTICO)

print("--- Proporción en Prueba ---")
table(datos_prueba$DIAGNOSTICO)


# --- ENTRENAMIENTO DEL MODELO XGBOOST ---

# Configurar el método de entrenamiento: validación cruzada de 10 pliegues (k-fold CV)
# Esto entrena el modelo 10 veces sobre diferentes subconjuntos de datos para asegurar su robustez
control_entrenamiento <- trainControl(method = "cv", number = 10)

# Entrenar el modelo de XGBoost
# La fórmula "DIAGNOSTICO ~ ." significa "predecir DIAGNOSTICO usando todas las demás variables"
set.seed(123) # Fijamos semilla para reproducibilidad
modelo_xgb <- train(DIAGNOSTICO ~ ., 
                    data = datos_entrenamiento, 
                    method = "xgbTree", # El método para Gradient Boosting
                    trControl = control_entrenamiento)

# Mostrar los resultados del entrenamiento
print(modelo_xgb)

# --- EVALUACIÓN DEL MODELO EN EL CONJUNTO DE PRUEBA ---

# Realizar predicciones en los datos de prueba
predicciones <- predict(modelo_xgb, newdata = datos_prueba)

# Crear y mostrar la Matriz de Confusión
#    Esta es la mejor forma de ver los resultados:
#    - Cuántos acertó y cuántos falló
#    - La exactitud final, sensibilidad, especificidad, etc.
matriz_confusion <- confusionMatrix(predicciones, datos_prueba$DIAGNOSTICO)

print(matriz_confusion)


# --- VER LA IMPORTANCIA DE LAS VARIABLES ---

# Calcular la importancia de cada variable en el modelo
importancia_variables <- varImp(modelo_xgb, scale = FALSE)

# Mostrar y graficar las variables más importantes
print(importancia_variables)
plot(importancia_variables)


# --- VER LA IEVOLUCION DEL MODELO ---

#  Extraer el data frame con los resultados del tuning
resultados_df <- as.data.frame(modelo_xgb$results)

#  Filtrar para la mejor combinación de los otros parámetros
#    y así poder ver claramente solo el efecto de 'nrounds'
mejores_params <- modelo_xgb$bestTune

resultados_filtrados <- resultados_df %>%
  filter(max_depth == mejores_params$max_depth,
         eta == mejores_params$eta,
         subsample == mejores_params$subsample) # Añade otros si es necesario

#  Crear el gráfico
ggplot(resultados_filtrados, aes(x = nrounds, y = Accuracy)) +
  geom_line(color = "dodgerblue", size = 1.2) +
  geom_point(color = "dodgerblue", size = 4, shape = 21, fill = "white", stroke = 1.5) +
  geom_vline(xintercept = modelo_xgb$bestTune$nrounds, linetype = "dashed", color = "red") +
  labs(
    title = "Evolución del Modelo vs. Número de Árboles",
    subtitle = paste("Rendimiento óptimo alcanzado en", modelo_xgb$bestTune$nrounds, "árboles"),
    x = "Número de Árboles (nrounds)",
    y = "Exactitud (Accuracy)"
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

# --------------------------------------------------------------------
# CONECTAR Y SUBIR A FIREBASE
# --------------------------------------------------------------------




