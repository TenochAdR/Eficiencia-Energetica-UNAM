# Análisis de Eficiencia Energética en Edificios

Este proyecto aplica técnicas de **Machine Learning en R (v4.3)** para predecir la **carga térmica de edificios** (Heating y Cooling Load), complementado con un **dashboard interactivo en Power BI** para el análisis de resultados.

---

## Tecnologías utilizadas
- **R** → Modelos de regresión (kNN, Árboles de Decisión, Regresión Lineal)
- **caret** → Entrenamiento y validación cruzada
- **ggplot2 / corrplot** → Análisis exploratorio y visualización
- **Power BI** → Dashboard interactivo y KPIs
- **Dataset** → Energy Efficiency Data Set (UCI Machine Learning Repository)

---

## Resultados clave
- El modelo **kNN** obtuvo el mejor desempeño con un **R² de 0.91**
- Se logró un **RMSE de 2.37**, indicando alta precisión predictiva
- Las variables más influyentes fueron:
  - Surface Area
  - Overall Height
  - Roof Area

Insight: La geometría del edificio tiene un impacto directo en su eficiencia energética, lo que sugiere que diseños más compactos pueden reducir el consumo.

---

## Estructura del Repositorio
* `/scripts`: Contiene el archivo `EICMR.R` con el pipeline de limpieza y modelado.
* `/data`: Archivos `.csv` procesados para alimentar el dashboard.
* `/docs`: Reporte final detallado en formato PDF.
* `/visuals`: Capturas de pantalla de las gráficas de correlación y la interfaz del Dashboard.

---

## Dashboard
El dashboard en Power BI permite:
- Comparar modelos (RMSE y R²)
- Analizar diferencias entre Heating vs Cooling
- Explorar la importancia de variables

## Visualización del Dashboard
![Dashboard de Eficiencia Energética](visuals/dashboard_final.png)

*Interfaz interactiva desarrollada en Power BI para el análisis de predicciones y métricas de desempeño.*

---

## Metodología
1. Limpieza y preparación de datos  
2. Análisis exploratorio (EDA)  
3. Separación de variables objetivo (Heating / Cooling)  
4. Entrenamiento de modelos con validación cruzada  
5. Evaluación con métricas (RMSE, R²)  
6. Visualización en Power BI  

---

## Autor
**Tenoch Adan Ruiz**  
Licenciatura en Informática — UNAM  

---

## Notas finales
Este proyecto demuestra la aplicación de técnicas de Machine Learning para resolver un problema real de eficiencia energética, combinando análisis estadístico, modelado predictivo y visualización de datos para la toma de decisiones.