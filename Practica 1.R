# SCRIPT R: PRÁCTICA DE MEDIDAS DE TENDENCIA CENTRAL
# Curso Cero de Estadística y Probabilidad

# =============================================================================
# 1. CONFIGURACIÓN INICIAL Y GENERACIÓN DE DATOS
# =============================================================================

# Limpiar entorno de trabajo
rm(list = ls())

# Instalar paquetes si no están instalados
if (!require("dplyr")) install.packages("dplyr")
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("moments")) install.packages("moments")

# Cargar librerías
library(dplyr)
library(ggplot2)
library(moments)

# Generar datos de ejemplo
set.seed(123) # Para reproducibilidad

# Datos de salarios mensuales (en miles de euros)
salarios <- c(
  rnorm(80, mean = 2.5, sd = 0.5),   # 80 salarios normales
  rnorm(15, mean = 5.0, sd = 1.0),   # 15 salarios altos
  rnorm(5, mean = 8.0, sd = 1.5)     # 5 salarios muy altos (posibles outliers)
)
salarios
summary(salarios)
boxplot(salarios)

# Datos de número de hijos por familia (variable discreta)
hijos <- c(
  rep(0, 25), rep(1, 40), rep(2, 30), rep(3, 15), 
  rep(4, 8), rep(5, 2), rep(6, 1)
)

# =============================================================================
# 2. MEDIDAS DE TENDENCIA CENTRAL - VARIABLE CUANTITATIVA CONTINUA (SALARIOS)
# =============================================================================

cat("=== MEDIDAS DE TENDENCIA CENTRAL - SALARIOS ===\n\n")

# Media
media_salarios <- mean(salarios)
media_salarios
cat("Media de salarios:", round(media_salarios, 2), "mil euros\n")

# Mediana
mediana_salarios <- median(salarios)
cat("Mediana de salarios:", round(mediana_salarios, 2), "mil euros\n")

# Moda (función personalizada)
calcular_moda <- function(x) {
  tabla_frecuencias <- table(x)
  moda <- as.numeric(names(tabla_frecuencias)[which.max(tabla_frecuencias)])
  return(moda)
}

moda_salarios <- calcular_moda(round(salarios, 1)) # Redondeamos para encontrar moda
cat("Moda aproximada de salarios:", moda_salarios, "mil euros\n")

# Comparación entre medidas
cat("\n--- COMPARACIÓN ---\n")
cat("Diferencia Media - Mediana:", round(media_salarios - mediana_salarios, 2), "mil euros\n")
cat("¿La media es mayor que la mediana?:", media_salarios > mediana_salarios, "\n")

# =============================================================================
# 3. MEDIDAS DE TENDENCIA CENTRAL - VARIABLE CUANTITATIVA DISCRETA (HIJOS)
# =============================================================================

cat("\n=== MEDIDAS DE TENDENCIA CENTRAL - NÚMERO DE HIJOS ===\n\n")

# Media
media_hijos <- mean(hijos)
cat("Media de hijos:", round(media_hijos, 2), "hijos por familia\n")

# Mediana
mediana_hijos <- median(hijos)
cat("Mediana de hijos:", mediana_hijos, "hijos por familia\n")

# Moda
moda_hijos <- calcular_moda(hijos)
cat("Moda de hijos:", moda_hijos, "hijos por familia\n")

# Frecuencias absolutas
cat("\nTabla de frecuencias - Número de hijos:\n")
print(table(hijos))

# =============================================================================
# 4. ANÁLISIS DE ROBUSTEZ - COMPARACIÓN MEDIA vs MEDIANA
# =============================================================================

cat("\n=== ANÁLISIS DE ROBUSTEZ ===\n\n")

# Datos originales
cat("Datos originales:\n")
cat("Media:", round(mean(salarios), 2), "- Mediana:", round(median(salarios), 2), "\n")

# Añadir un outlier extremo
salarios_con_outlier <- c(salarios, 50) # Salario extremadamente alto

cat("\nCon outlier extremo (50,000 euros):\n")
cat("Media:", round(mean(salarios_con_outlier), 2), "- Mediana:", round(median(salarios_con_outlier), 2), "\n")

cat("Cambio en la media:", round(mean(salarios_con_outlier) - mean(salarios), 2), "\n")
cat("Cambio en la mediana:", round(median(salarios_con_outlier) - median(salarios), 2), "\n")

# =============================================================================
# 5. VISUALIZACIONES
# =============================================================================

# Histograma de salarios con medidas de tendencia central
ggplot(data.frame(Salarios = salarios), aes(x = Salarios)) +
  geom_histogram(aes(y = ..density..), bins = 20, fill = "lightblue", color = "black", alpha = 0.7) +
  geom_density(color = "red", linewidth = 1) +
  geom_vline(aes(xintercept = media_salarios, color = "Media"), linewidth = 1.5, linetype = "solid") +
  geom_vline(aes(xintercept = mediana_salarios, color = "Mediana"), linewidth = 1.5, linetype = "dashed") +
  geom_vline(aes(xintercept = moda_salarios, color = "Moda"), linewidth = 1.5, linetype = "dotted") +
  scale_color_manual(name = "Medidas", 
                     values = c("Media" = "blue", "Mediana" = "green", "Moda" = "orange")) +
  labs(title = "Distribución de Salarios con Medidas de Tendencia Central",
       x = "Salarios (miles de euros)",
       y = "Densidad") +
  theme_minimal()

# Diagrama de barras para número de hijos
hijos_df <- data.frame(Hijos = factor(hijos))
ggplot(hijos_df, aes(x = Hijos)) +
  geom_bar(fill = "steelblue", alpha = 0.7) +
  geom_vline(aes(xintercept = as.numeric(factor(media_hijos))), 
             color = "red", linewidth = 1, linetype = "dashed") +
  annotate("text", x = media_hijos + 0.5, y = 30, 
           label = paste("Media =", round(media_hijos, 2)), color = "red") +
  labs(title = "Distribución del Número de Hijos por Familia",
       x = "Número de Hijos",
       y = "Frecuencia") +
  theme_minimal()

# =============================================================================
# 6. PROPIEDADES DE CAMBIO DE ORIGEN Y ESCALA
# =============================================================================

cat("\n=== PROPIEDADES DE CAMBIO DE ORIGEN Y ESCALA ===\n\n")

# Transformación lineal: Y = a + bX
a <- 10
b <- 2
salarios_transformados <- a + b * salarios

cat("Transformación: Y = 10 + 2*X\n")
cat("Media original:", round(mean(salarios), 2), "\n")
cat("Media transformada:", round(mean(salarios_transformados), 2), "\n")
cat("Media teórica (10 + 2*media):", round(10 + 2 * mean(salarios), 2), "\n")

cat("\nMediana original:", round(median(salarios), 2), "\n")
cat("Mediana transformada:", round(median(salarios_transformados), 2), "\n")
cat("Mediana teórica (10 + 2*mediana):", round(10 + 2 * median(salarios), 2), "\n")

# =============================================================================
# 7. RESUMEN COMPLETO
# =============================================================================

cat("\n=== RESUMEN COMPLETO ===\n\n")

# Función para resumen completo
resumen_completo <- function(x, nombre) {
  cat("=== RESUMEN PARA", nombre, "===\n")
  cat("Media:", round(mean(x), 4), "\n")
  cat("Mediana:", round(median(x), 4), "\n")
  cat("Moda:", calcular_moda(round(x, 1)), "\n")
  cat("Mínimo:", round(min(x), 4), "\n")
  cat("Máximo:", round(max(x), 4), "\n")
  cat("Rango:", round(max(x) - min(x), 4), "\n")
  cat("Desviación estándar:", round(sd(x), 4), "\n")
  cat("Coeficiente de variación:", round(sd(x)/mean(x), 4), "\n")
  cat("Asimetría:", round(skewness(x), 4), "\n\n")
}

resumen_completo(salarios, "SALARIOS")
resumen_completo(hijos, "NÚMERO DE HIJOS")

# =============================================================================
# 8. EJERCICIOS PRÁCTICOS
# =============================================================================

cat("=== EJERCICIOS PRÁCTICOS ===\n\n")

# Ejercicio 1: Comparar eficiencia vs robustez
cat("Ejercicio 1: Eficiencia vs Robustez\n")
cat("¿Qué medida es más afectada por outliers? Media\n")
cat("¿Qué medida es más eficiente con datos normales? Media\n")

# Ejercicio 2: Elección de medida adecuada
cat("\nEjercicio 2: Elección de medida adecuada\n")
cat("Para salarios con outliers, ¿qué medida preferirías? Mediana\n")
cat("Para número de hijos, ¿qué medida es más representativa? Moda\n")

# Ejercicio 3: Interpretación de resultados
cat("\nEjercicio 3: Interpretación\n")
cat("Cuando media > mediana: Distribución asimétrica positiva\n")
cat("Cuando media < mediana: Distribución asimétrica negativa\n")
cat("Cuando media = mediana: Distribución simétrica\n")

# Mensaje final
cat("\n=== ANÁLISIS COMPLETADO ===\n")
cat("Se han practicado los conceptos de:\n")
cat("- Media, Mediana y Moda\n")
cat"- Propiedades de robustez\n")
cat("- Efecto de transformaciones lineales\n")
cat("- Visualización de medidas de tendencia central\n")
cat("- Comparación entre variables continuas y discretas\n")