# ============================================
# PROYECTO: EFICIENCIA ENERGÉTICA EN EDIFICIOS
# ============================================
# Autor: [Tenoch Adan Ruiz]
# Fecha: Abril 2026

# --------------------------------------------
# 1. CONFIGURACIÓN Y LIBRERÍAS
# --------------------------------------------
setwd("C:/EICMR")
getwd()

library(tidyverse)
library(caret)
library(ggplot2)

# Instalar y cargar corrplot
if(!require(corrplot)){
  install.packages("corrplot")
  library(corrplot)
}

#Instalar y cargar rpart.plot
if(!require(rpart.plot)){
  install.packages("rpart.plot")
  library(rpart.plot)
}

#Instalar y cargar Metrics
if(!require(Metrics)){
  install.packages("Metrics")
  library(Metrics)
}

# --------------------------------------------
# 2. PREPARACION DE DATOS
# --------------------------------------------

# --------------------------------------------
# 2.1 CARGA DE DATOS
# --------------------------------------------
setwd("C:/EICMR/")  # Ajusta si es necesario

data <- read.csv("ENB2012_data.csv")

# ---------------------------
# 2.2 LIMPIEZA DE DATOS
# ---------------------------
data <- na.omit(data)

colnames(data) <- c("Relative_Compactness", "Surface_Area", "Wall_Area",
                    "Roof_Area", "Overall_Height", "Orientation",
                    "Glazing_Area", "Glazing_Area_Distribution",
                    "Heating_Load", "Cooling_Load")

# ------------------------------------------
# 2.3 SPLIT TRAIN / TEST (ANTI-DATA LEAKAGE)
# ------------------------------------------
set.seed(123)

train_index <- createDataPartition(data$Heating_Load, p = 0.8, list = FALSE)

train_data <- data[train_index, ]
test_data  <- data[-train_index, ]

# --------------------------------------
# 2.3.1 PREPARACION POR VARIABLE OBJETO
# --------------------------------------
# Para Heating (eliminamos Cooling)
train_data_heat <- train_data %>% select(-Cooling_Load)
test_data_heat  <- test_data %>% select(-Cooling_Load)

# Para Cooling (eliminamos Heating)
train_data_cool <- train_data %>% select(-Heating_Load)
test_data_cool  <- test_data %>% select(-Heating_Load)

# ---------------------------
# 2.4 VALIDACIÓN DE DATOS
# ---------------------------
print(dim(data))
print(summary(data))

# ==========================================
# 2.5 ESTADÍSTICA DESCRIPTIVA
# ==========================================
cat("\n==============================\n")
cat("ESTADÍSTICA DESCRIPTIVA\n")
cat("==============================\n")

# Función para generar estadísticas
calc_stats <- function(df, tipo){
  
  # Solo variables numéricas
  df_num <- df[, sapply(df, is.numeric)]
  
  data.frame(
    Variable = colnames(df_num),
    Media = sapply(df_num, mean, na.rm = TRUE),
    Desviacion = sapply(df_num, sd, na.rm = TRUE),
    Min = sapply(df_num, min, na.rm = TRUE),
    Max = sapply(df_num, max, na.rm = TRUE),
    Tipo = tipo
  )
}

# Estadísticas separadas
stats_heat <- calc_stats(train_data_heat, "Heating")
stats_cool <- calc_stats(train_data_cool, "Cooling")

# Unificación
stats_final <- rbind(stats_heat, stats_cool)

# Ver resultado
print(stats_final)

# Guardar tabla
write.csv(stats_final, "estadistica_descriptiva.csv", row.names = FALSE)

# ---------------------------
# 2.5.2 MATRIZ DE CORRELACIÓN
# ---------------------------
cor_matrix <- cor(data)

png("correlacion_descriptiva.png", width = 800, height = 600)
corrplot(cor_matrix, method = "color", addCoef.col = "black", tl.col = "black")
dev.off()

# ---------------------------
# 2.5.3 INTERPRETACIÓN AUTOMÁTICA
# ---------------------------
cat("\nINTERPRETACIÓN:\n")
cat("- Las variables geométricas como altura, área de techo y superficie total muestran una fuerte relación con la eficiencia energética.\n")
cat("- La variable Orientation presenta correlación cercana a cero, lo que indica un impacto poco significativo en la predicción.\n")

# --------------------------------------------
# 3. ANÁLISIS VISUAL DE LA EDIFICACIÓN
# --------------------------------------------

# ---------------------------
# 3.1 HISTOGRAMA
# ---------------------------
plot_hist <- ggplot(data, aes(x = Heating_Load)) +
  geom_histogram(bins = 30, fill = "#2E86C1", color = "black", alpha = 0.8) +
  ggtitle("Distribución de Heating Load") +
  xlab("Heating Load") +
  ylab("Frecuencia") +
  theme_minimal()

plot_hist

ggsave("hist_heating_load.png", plot = plot_hist, width = 8, height = 5, dpi = 300)

# ---------------------------
# 3.2 SCATTER PLOT
# ---------------------------
plot_scatter <- ggplot(data, aes(x = Surface_Area, y = Heating_Load)) +
  geom_point(color = "#1F618D", alpha = 0.6) +
  geom_smooth(method = "lm", color = "#E74C3C") +
  ggtitle("Surface Area vs Heating Load") +
  theme_minimal()

plot_scatter

ggsave("scatter_surface_heating.png", plot = plot_scatter, width = 8, height = 5, dpi = 300)

# ---------------------------
# 3.3 CORRELACIÓN
# ---------------------------
cor_matrix <- cor(data)

corrplot(cor_matrix, method = "color", type = "upper", tl.cex = 0.8)

# Guardar matriz de correlación como imagen
png("correlacion.png", width = 800, height = 600)

corrplot(cor_matrix, method = "color", type = "upper", tl.cex = 0.8)

dev.off()

# ===========================================================================
# 4. DESARROLLO DE MODELOS DE REGRESIÓN: CALEFACCIÓN SIN SESGO (ANTI-LEAKAGE)
# ===========================================================================

# ---------------------------
# 4.1 MODELO LINEAL
# ---------------------------
set.seed(123)

train_control <- trainControl(method = "cv", number = 10)

model_lm <- train(
  Heating_Load ~ ., 
  data = train_data_heat,
  method = "lm",
  trControl = train_control
)

print(model_lm)

# ---------------------------
# 4.1.1 GRÁFICA REGRESIÓN LINEAL
# ---------------------------
pred_lm <- predict(model_lm, test_data_heat)

plot_lm <- ggplot(data.frame(Real = test_data$Heating_Load, Predicho = pred_lm),
                  aes(x = Real, y = Predicho)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, color = "red") +
  ggtitle("Regresión Lineal: Real vs Predicho") +
  theme_minimal()

plot_lm

ggsave("lm_pred_vs_real.png", plot = plot_lm, width = 8, height = 5, dpi = 300)

# ---------------------------
# 4.2 ÁRBOL DE DECISIÓN
# ---------------------------
set.seed(123)

model_tree <- train(
  Heating_Load ~ ., 
  data = train_data_heat,
  method = "rpart",
  trControl = train_control,
  na.action = na.omit
)

print(model_tree)

# -------------------------------
# 4.2.1 GRÁFICA ÁRBOL DE DECISIÓN
# -------------------------------
rpart.plot(model_tree$finalModel)

png("arbol_decision.png", width = 800, height = 600)
rpart.plot(model_tree$finalModel)
dev.off()

# ---------------------------
# 4.3 MODELO kNN
# ---------------------------
set.seed(123)

model_knn <- train(
  Heating_Load ~ ., 
  data = train_data_heat,
  method = "knn",
  trControl = train_control,
  preProcess = c("center", "scale"),
  tuneLength = 10
)

print(model_knn)

# ---------------------------
# 4.3.1 GRAFICA kNN (k vs RMSE)
# ---------------------------
plot_knn <- ggplot(model_knn$results, aes(x = k, y = RMSE)) +
  geom_line(color = "blue") +
  geom_point(color = "red") +
  ggtitle("kNN: Número de vecinos vs RMSE") +
  xlab("Número de vecinos (k)") +
  ylab("RMSE") +
  theme_minimal()

plot_knn

ggsave("knn_rmse.png", plot = plot_knn, width = 8, height = 5, dpi = 300)

# ---------------------------
# 4.3.2 PREDICCIONES vs REAL (kNN)
# ---------------------------
pred_knn <- predict(model_knn, test_data_heat)

plot_pred <- ggplot(data.frame(Real = test_data$Heating_Load, Predicho = pred_knn),
                    aes(x = Real, y = Predicho)) +
  geom_point(color = "darkgreen", alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, color = "red") +
  ggtitle("kNN: Valores reales vs predichos") +
  theme_minimal()

plot_pred

ggsave("knn_pred_vs_real.png", plot = plot_pred, width = 8, height = 5, dpi = 300)

# ----------------------------------
# 4.4 PREDICCIONES Y MÉTRICAS REALES 
# ----------------------------------

#------------------------
# 4.4.1 PREDICCION ARBOL
#------------------------
pred_tree <- predict(model_tree, test_data_heat)

#-----------
# 4.4.2 RMSE
#-----------
rmse_lm   <- rmse(test_data$Heating_Load, pred_lm)
rmse_tree <- rmse(test_data$Heating_Load, pred_tree)
rmse_knn  <- rmse(test_data$Heating_Load, pred_knn)

#----------
# 4.4.3 R²
#----------
r2_lm   <- cor(test_data$Heating_Load, pred_lm)^2
r2_tree <- cor(test_data$Heating_Load, pred_tree)^2
r2_knn  <- cor(test_data$Heating_Load, pred_knn)^2

# -----------------------------
# 5. RESULTADOS Y COMPARATIVA
# -----------------------------

# ---------------------------
# 5.1 COMPARACIÓN DE MODELOS
# ---------------------------
results <- data.frame(
  Modelo = c("Regresion Lineal", "Arbol de Decision", "kNN"),
  RMSE = c(rmse_lm, rmse_tree, rmse_knn),
  Rsquared = c(r2_lm, r2_tree, r2_knn)
)

print(results)

# ---------------------------
# 5.1.1 GRAFICA DE COMPARACIÓN
# ---------------------------
plot_models <- ggplot(results, aes(x = Modelo, y = RMSE, fill = Modelo)) +
  geom_bar(stat = "identity") +
  ggtitle("Comparación de Modelos (RMSE)") +
  ylab("Error (RMSE)") +
  theme_minimal()

plot_models

ggsave("comparacion_modelos.png", plot = plot_models, width = 8, height = 5, dpi = 300)

# ---------------------------
# 5.2 GRAFICA DE R²
# ---------------------------
plot_r2 <- ggplot(results, aes(x = Modelo, y = Rsquared, fill = Modelo)) +
  geom_bar(stat = "identity") +
  ggtitle("Comparación de Modelos (R²)") +
  ylab("R²") +
  theme_minimal()

plot_r2

ggsave("comparacion_r2.png", plot = plot_r2, width = 8, height = 5, dpi = 300)

# ============================================================================
# 6. DESARROLLO DE MODELOS DE REGRESIÓN: ENFRIAMIENTO SIN SESGO (ANTI-LEAKAGE)
# ============================================================================
set.seed(123)

# ---------------------------
# 6.1 MODELO LINEAL
# ---------------------------
set.seed(123)

model_lm_cool <- train(
  Cooling_Load ~ .,
  data = train_data_cool,
  method = "lm",
  trControl = train_control
)

# ------------------------------
# 6.1.1 GRÁFICA REGRESIÓN LINEAL 
# ------------------------------
# Creamos las predicciones lineales
pred_lm_cool <- predict(model_lm_cool, test_data_cool)

plot_lm_cool <- ggplot(data.frame(Real = test_data$Cooling_Load, Predicho = pred_lm_cool),
                       aes(x = Real, y = Predicho)) +
  geom_point(color = "mediumpurple3", alpha = 0.6) + # Color distinto para diferenciar de Heating
  geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
  ggtitle("Regresión Lineal Cooling: Real vs Predicho") +
  xlab("Valores Reales (Cooling Load)") +
  ylab("Valores Predichos") +
  theme_minimal()

plot_lm_cool

ggsave("lm_pred_vs_real_cooling.png", plot = plot_lm_cool, width = 8, height = 5, dpi = 300)

# ---------------------------
# 6.2 ÁRBOL DE DECISIÓN
# ---------------------------
set.seed(123)

model_tree_cool <- train(
  Cooling_Load ~ ., 
  data = train_data_cool,
  method = "rpart",
  trControl = train_control
)

# -----------------------------
# 6.2.1 VISUALIZACIÓN DEL ÁRBOL
# -----------------------------
library(rpart.plot)

png("arbol_cooling.png", width = 800, height = 600)
rpart.plot(model_tree_cool$finalModel)
dev.off()

# ---------------------------
# 6.3 MODELO kNN
# ---------------------------
set.seed(123)

model_knn_cool <- train(
  Cooling_Load ~ ., 
  data = train_data_cool,
  method = "knn",
  trControl = train_control,
  preProcess = c("center", "scale"),
  tuneLength = 10
)
# ---------------------------
# 6.3.1 GRÁFICA kNN
# ---------------------------
plot_knn_cool <- ggplot(model_knn_cool$results, aes(x = k, y = RMSE)) +
  geom_line(color = "purple") +
  geom_point(color = "black") +
  ggtitle("kNN Cooling: k vs RMSE (Datos Escalados)") +
  theme_minimal()

plot_knn_cool
ggsave("knn_cooling_rmse.png", plot = plot_knn_cool, width = 8, height = 5)

# ------------------------------------
# 6.4 PREDICCIONES Y MÉTRICAS REALES
# ------------------------------------
pred_lm_cool   <- predict(model_lm_cool, test_data_cool)
pred_tree_cool <- predict(model_tree_cool, test_data_cool)
pred_knn_cool  <- predict(model_knn_cool, test_data_cool)

#-----------
# 6.4.1 RMSE
#-----------
rmse_lm_cool   <- Metrics::rmse(test_data$Cooling_Load, pred_lm_cool)
rmse_tree_cool <- Metrics::rmse(test_data$Cooling_Load, pred_tree_cool)
rmse_knn_cool  <- Metrics::rmse(test_data$Cooling_Load, pred_knn_cool)

#---------
# 6.4.2 R2
#---------
r2_lm_cool   <- cor(test_data$Cooling_Load, pred_lm_cool)^2
r2_tree_cool <- cor(test_data$Cooling_Load, pred_tree_cool)^2
r2_knn_cool  <- cor(test_data$Cooling_Load, pred_knn_cool)^2

# -----------------------------
# 7. RESULTADOS Y COMPARATIVA
# -----------------------------
results_cool <- data.frame(
  Modelo = c("Regresion Lineal", "Arbol de Decision", "kNN"),
  RMSE = c(rmse_lm_cool, rmse_tree_cool, rmse_knn_cool),
  Rsquared = c(r2_lm_cool, r2_tree_cool, r2_knn_cool)
)

print("Resultados Finales Cooling:")
print(results_cool)

# -------------------------------------------
# 8. COMPARACIÓN HEATING LOAD vs COOLING LOAD
# -------------------------------------------
results$Tipo <- "Heating"
results_cool$Tipo <- "Cooling"

results_total <- rbind(results, results_cool)

#---------
# 8.1 RMSE
#---------
plot_compare_rmse <- ggplot(results_total, aes(x = Modelo, y = RMSE, fill = Tipo)) +
  geom_bar(stat = "identity", position = "dodge") +
  ggtitle("Comparación Heating vs Cooling (RMSE)") +
  theme_minimal()

plot_compare_rmse

ggsave("comparacion_heating_vs_cooling_rmse.png", plot = plot_compare_rmse, width = 8, height = 5, dpi = 300)

#-------
# 8.2 R²
#-------
plot_compare_r2 <- ggplot(results_total, aes(x = Modelo, y = Rsquared, fill = Tipo)) +
  geom_bar(stat = "identity", position = "dodge") +
  ggtitle("Comparación Heating vs Cooling (R²)") +
  theme_minimal()

plot_compare_r2

ggsave("comparacion_heating_vs_cooling_r2.png", plot = plot_compare_r2, width = 8, height = 5, dpi = 300)

# --------------------------------
# 9. IMPORTANCIA DE LAS VARIABLES
# --------------------------------
importancia_heat <- varImp(model_knn)
importancia_cool <- varImp(model_knn_cool)

plot(importancia_heat, main="Importancia: Heating")
plot(importancia_cool, main="Importancia: Cooling")

png("importancia_variables_heating.png", width = 800, height = 600)
plot(importancia_heat)
dev.off()

png("importancia_variables_cooling.png", width = 800, height = 600)
plot(importancia_cool)
dev.off()

# -------------------------------------
# 9. MOSTRAR VARIABLES MAS IMPORTANTES
# -------------------------------------
cat("\n--- VARIABLES MÁS IMPORTANTES ---\n")

cat("\nHeating Load:\n")
print(importancia_heat$importance[
  order(-importancia_heat$importance$Overall), , drop = FALSE
])

cat("\nCooling Load:\n")
print(importancia_cool$importance[
  order(-importancia_cool$importance$Overall), , drop = FALSE
])

# ---------------------------
# 10. CONCLUSIONES AUTOMÁTICAS
# ---------------------------

#-----------------------------------------
# 10.1 BUSCAR EL MERJOR DE CADA CATEGORIA
#-----------------------------------------
mejor_heat <- results[which.min(results$RMSE), ]
mejor_cool <- results_cool[which.min(results_cool$RMSE), ]

cat("\n--- RESUMEN DE HIPÓTESIS ---\n")
cat("1. Para HEATING, el mejor modelo es:", mejor_heat$Modelo, "con RMSE de", round(mejor_heat$RMSE, 4), "\n")
cat("2. Para COOLING, el mejor modelo es:", mejor_cool$Modelo, "con RMSE de", round(mejor_cool$RMSE, 4), "\n")

#------------------------
# 10.2 COMPARACION GLOBAL
#------------------------
if(mejor_heat$RMSE < mejor_cool$RMSE) {
  cat("Conclusión: La carga de Calefacción es más predecible que la de Enfriamiento.\n")
} else {
  cat("Conclusión: La carga de Enfriamiento es más predecible que la de Calefacción.\n")
}

#----------------------------------
# 11 TABLA COMPARATIVA DE MODELOS
#----------------------------------

results$Tipo <- "Heating"
results_cool$Tipo <- "Cooling"

results_dashboard <- rbind(results, results_cool)

write.csv(results_dashboard, "dashboard_modelos.csv", row.names = FALSE)

cat("\n[LOG]: Tabla unificada 'dashboard_modelos.csv' generada con éxito.\n")