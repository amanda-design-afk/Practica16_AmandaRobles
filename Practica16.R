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

#5. Diagnóstico del modelo

#Multicolinealidad
vif(modelo)

#Homocedasticidad (Breusch-Pagan)
bptest(modelo)

# Autocorrelación (Durbin-Watson)
dwtest(modelo)

#Gráficos de diagnóstico
par(mfrow = c(2, 2))
plot(modelo)

#6. Resultados

#Coeficientes en formato ordenado
tidy(modelo, conf.int = TRUE)

#Métricas del modelo
glance(modelo)

