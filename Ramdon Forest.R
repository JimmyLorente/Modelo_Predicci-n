# 1. Cargamos la librería necesaria.
if(!require("mlr3verse")) install.packages("mlr3verse")
if(!require("mlr3tuning")) install.packages("mlr3tuning")
if(!require("mlr3viz")) install.packages("mlr3viz")
if(!require("ggplot2")) install.packages("ggplot2")
if(!require("data.table")) install.packages("data.table")
install.packages("ranger")
library(mlr3verse)
library(mlr3tuning)
library(mlr3viz)
library(ggplot2)
library(data.table)

# 2. Definimos nuestro nuevo aprendiz: Random Forest.
#    Le damos un 'id' para identificarlo fácilmente en las comparaciones.
learner_rf <- lrn("classif.ranger", predict_type = "prob", id = "Random_Forest")

# 3 Imprimimos la información para confirmar que se ha creado.
cat("--- Nuevo aprendiz definido exitosamente ---\n")
print(learner_rf)

# 4. Ejecutamos el resampling para el NUEVO aprendiz de Random Forest.
cat("--- Evaluando el Random Forest con Validación Cruzada... ---\n")
set.seed(123) # Usamos la misma semilla para una comparación justa
resample_result_rf <- resample(
  task = task_diabetes,
  learner = learner_rf,
  resampling = resampling_strategy,
  store_models = TRUE
)


# 5. Vemos el rendimiento promedio del Random Forest.
cat("--- Resultados Promedio (Random Forest) ---\n")
print(resample_result_rf$aggregate(our_measures))

# Aqui el pipeline

# 6. (Reutilizamos el preprocesador de escalado que ya conocemos)
po_scaler <- po("scale")

# 7. (Reutilizamos el aprendiz de Random Forest que ya creamos)
# learner_rf <- lrn("classif.ranger", ...)

# 8. Unimos el preprocesador y el aprendiz de Random Forest en un nuevo "Graph".
graph_rf <- po_scaler %>>% learner_rf

# 9. Convertimos el Graph en un GraphLearner.
#    Este es nuestro "super aprendiz" de Random Forest con preprocesado.
pipeline_learner_rf <- GraphLearner$new(graph_rf)

cat("--- Pipeline y Aprendiz de Random Forest creados exitosamente ---\n")
print(pipeline_learner_rf)


# Validación Cruzada del Pipeline de Random Forest

# 10. (Asegúrate de tener todos los objetos necesarios creados:
#    task_diabetes, learner_rf, resampling_strategy, our_measures, po_scaler)

#11.  Verificamos cada objeto necesario y mostramos un mensaje
ls()

#12. Creamos el pipeline de Random Forest 
graph_rf <- po("scale") %>>% learner_rf
pipeline_learner_rf <- GraphLearner$new(graph_rf)

#13. Ejecutamos el resampling para el pipeline de Random Forest.
cat("--- Evaluando el Pipeline de Random Forest con Validación Cruzada... ---\n")
set.seed(123) # Usamos la misma semilla para una comparación justa
resample_result_rf_pipe <- resample(
  task = task_diabetes,
  learner = pipeline_learner_rf,
  resampling = resampling_strategy,
  store_models = TRUE
)

#14. Vemos el rendimiento promedio del pipeline de Random Forest.
cat("--- Resultados Promedio (Pipeline de Random Forest) ---\n")
print(resample_result_rf_pipe$aggregate(our_measures))


# Optimización de Hiperparámetros

# 15. Definimos el aprendiz que queremos optimizar (nuestro Random Forest).
learner_rf_to_tune <- lrn("classif.ranger", predict_type = "prob", id = "Random_Forest")

# 16. Definimos el "espacio de búsqueda": qué valores queremos probar para cada hiperparámetro.
#    - mtry: probaremos valores enteros entre 2 y 10.
#    - min.node.size: probaremos valores enteros entre 1 y 10.
search_space <- ps(
  mtry = p_int(lower = 2, upper = 10),
  min.node.size = p_int(lower = 1, upper = 10)
)

# 17. Definimos el método de evaluación: cómo mediremos el rendimiento de cada combinación.
#    Usaremos validación cruzada de 3 pliegues para que sea más rápido.
resampling_inner <- rsmp("cv", folds = 3)

# 18. Creamos la "Instancia de Optimización" que une todo.
#    - task: nuestros datos.
#    - learner: el modelo a optimizar.
#    - resampling: la estrategia de evaluación.
#    - measure: la métrica a maximizar (AUC).
#    - search_space: los rangos de valores a probar.
#    - terminator: cuándo parar la búsqueda (después de 20 intentos).
instance <- TuningInstanceSingleCrit$new(
  task = task_diabetes,
  learner = learner_rf_to_tune,
  resampling = resampling_inner,
  measure = msr("classif.auc"),
  search_space = search_space,
  terminator = trm("evals", n_evals = 20)
)

# 19. Seleccionamos un "Optimizador" (Tuner).
#    Usaremos "Random Search", que prueba combinaciones al azar. Es muy eficiente.
tuner <- tnr("random_search")

# 20. ¡Ejecutamos la optimización!
#    ESTE PASO PUEDE TARDAR VARIOS MINUTOS.
set.seed(123)
tuner$optimize(instance)

# 21. Vemos los resultados.
#    Esto nos mostrará la mejor combinación encontrada y el AUC que logró.
cat("--- Mejor Combinación de Hiperparámetros Encontrada ---\n")
print(instance$result_learner_param_vals)
cat("\n--- Mejor Puntuación AUC Lograda ---\n")
print(instance$result_y)

#  Entrenar el Modelo Final

# 22. Obtenemos los mejores hiperparámetros que encontró el optimizador.
best_params <- instance$result_learner_param_vals

# 23. Creamos un nuevo aprendiz de Random Forest.
learner_rf_final <- lrn("classif.ranger", predict_type = "prob")

# 24. Le asignamos los hiperparámetros óptimos que encontramos.
learner_rf_final$param_set$values <- best_params
               
# 25. Entrenamos el modelo final usando TODOS los datos de la tarea.
cat("--- Entrenando el modelo final optimizado con todos los datos... ---\n")
learner_rf_final$train(task_diabetes)

#Validación Cruzada 

# 26. Obtenemos los mejores hiperparámetros que encontró el optimizador.
best_params <- instance$result_learner_param_vals

# 27. Creamos un nuevo aprendiz de Random Forest.
learner_rf_optimized <- lrn("classif.ranger", predict_type = "prob")

# 28. Le asignamos los hiperparámetros óptimos que encontramos.
learner_rf_optimized$param_set$values <- best_params

# 29. Ejecutamos la validación cruzada final sobre este modelo optimizado.
cat("--- Realizando la validación final del modelo optimizado... ---\n")
set.seed(123) # Para resultados reproducibles
resample_result_final <- resample(
  task = task_diabetes,
  learner = learner_rf_optimized,
  resampling = resampling_strategy
)

# 30. Mostramos el resultado final
cat("\n--- Rendimiento Final Validado (Random Forest Optimizado) ---\n")
print(resample_result_final$aggregate(our_measures))

#Grafico de Distribucion de los residuos del modelo 

# 2. (Asegúrate de tener el objeto 'instance' del paso de optimización)
#    Creamos nuestro aprendiz de Random Forest optimizado.
best_params <- instance$result_learner_param_vals
learner_rf_optimized <- lrn("classif.ranger", predict_type = "prob")
learner_rf_optimized$param_set$values <- best_params

# 3. Ejecutamos el resampling, asegurándonos de guardar las predicciones.
set.seed(123)
resample_result_final <- resample(
  task = task_diabetes,
  learner = learner_rf_optimized,
  resampling = resampling_strategy,
  store_models = TRUE # ¡Clave para guardar las predicciones!
)

# 4. Extraemos y unimos las predicciones individuales de forma robusta.
predicciones_por_pliegue <- resample_result_final$predictions()
lista_de_tablas <- lapply(predicciones_por_pliegue, as.data.table)
predicciones_finales <- rbindlist(lista_de_tablas)

# 5. Calculamos el residuo para cada predicción.
predicciones_finales[, residuo := {
  prob_correcta <- ifelse(truth == "Diabetes", prob.Diabetes, prob.No_Diabetes)
  1 - prob_correcta
}]

# 6. Generamos el histograma de la distribución de los residuos.
ggplot(predicciones_finales, aes(x = residuo)) +
  geom_histogram(bins = 20, fill = "darkgreen", alpha = 0.8) +
  labs(title = "Distribución de Residuos (Random Forest Optimizado)",
       x = "Residuo (1 - Probabilidad de la clase correcta)",
       y = "Frecuencia") +
  theme_minimal()


#Grafico de la optimizacion de los hiperparametros

# 2. Recreamos y ejecutamos la instancia de optimización.
#    ESTE PASO PUEDE TARDAR UNOS MINUTOS.
learner_rf_to_tune <- lrn("classif.ranger", predict_type = "prob")
search_space <- ps(
  mtry = p_int(lower = 2, upper = 10),
  min.node.size = p_int(lower = 1, upper = 10)
)
instance <- TuningInstanceSingleCrit$new(
  task = task_diabetes,
  learner = learner_rf_to_tune,
  resampling = rsmp("cv", folds = 3),
  measure = msr("classif.auc"),
  search_space = search_space,
  terminator = trm("evals", n_evals = 20)
)
tuner <- tnr("random_search")
set.seed(123)
tuner$optimize(instance)

# 3. Extraemos los resultados de la optimización a una tabla.
tuning_results <- as.data.table(instance$archive)

# 4. Creamos el gráfico de dispersión (scatter plot).
ggplot(
  data = tuning_results,
  aes(x = mtry, y = classif.auc, color = min.node.size, size = min.node.size)
) +
  geom_point(alpha = 0.8) + # Dibuja los puntos
  scale_color_gradient(low = "blue", high = "red") + # Define la paleta de colores
  labs(
    title = "Rendimiento del Modelo vs. Hiperparámetros",
    x = "Número de Variables (mtry)",
    y = "AUC (Validación Cruzada)",
    color = "Min. Node Size", # Leyenda para el color
    size = "Min. Node Size"  # Leyenda para el tamaño
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))
