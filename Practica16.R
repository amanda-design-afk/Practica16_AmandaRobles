## Práctica 16
## Amanda Robles
# Tue May  5 12:28:41 2026 ------------------------------


##Vamos a realizar una regresión lineal con los datos PISA

#1. Cargamos librerias

library(haven)
library(tidyverse)
library(car)
library(lmtest)
library(ggfortify)
library(broom)

#2. Cargar los datos

datos <- read_sav("PISA22SP.sav")
glimpse(datos)

#3. Explorar y limpiar

#Estadísticos descriptivos
summary(datos)

#Ver valores perdidos
colSums(is.na(datos))

#Eliminar casos con NA en las variables del modelo
datos_limpio <- datos %>%
  select(mates, hisei, status, meduc, peduc, genero, edad, peso) %>%  
  drop_na()

#4. Especificar y estimar el modelo

#Predecir puntuación en matemáticas
modelo <- lm(mates ~ hisei + status + meduc + peduc + genero + edad,
             data = datos_limpio,
             weights = peso)   # <-- usar el peso muestral de PISA

summary(modelo)

#El modelo es estadísticamente significativo (F = 779.9, p < 2.2e-16), pero el 
#R² = 0.148 indica que estas 6 variables solo explican el 14.8% de la varianza 
#en la puntuación de matemáticas. Es un ajuste modesto, lo cual es habitual en 
#PISA, donde influyen muchos otros factores (calidad del centro, motivación, etc.).

#5. Diagnóstico del modelo

#Multicolinealidad
vif(modelo)

#el modelo tiene un problema leve-moderado de multicolinealidad localizado en status, 
#lo que ayuda a explicar los signos negativos en meduc y peduc que aparecían en 
#los coeficientes. El resto del modelo es estructuralmente limpio.

#Homocedasticidad (Breusch-Pagan)
bptest(modelo)

#Con un p-valor tan extremadamente pequeño, se rechaza la hipótesis nula de 
#homocedasticidad. Esto significa que los residuos del modelo no tienen varianza 
#constante — hay heterocedasticidad significativa.

# Autocorrelación (Durbin-Watson)
dwtest(modelo)

#No podemos realizar esta prueba, ya que, no aplicable la autocorrelación 
#en regresión ponderada con datos transversales

#Gráficos de diagnóstico
par(mfrow = c(2, 2))
plot(modelo)

#6. Resultados

#Coeficientes en formato ordenado
tidy(modelo, conf.int = TRUE)

#Métricas del modelo
glance(modelo)

