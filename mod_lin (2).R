# =====================================================================
# Script: mod_lin.R
# Autor: Angie Gisela Palacios Torres
# Descripción: Replicación del modelo lineal y figuras del artículo
# =====================================================================

# 1. Leer la base de datos "datos" desde el repositorio
datos <- read.csv("datos.csv", header = TRUE, sep = ",", check.names = FALSE, encoding = "UTF-8")

datos$Sexo <- as.factor(datos$Sexo)
datos$`¿Hace AF?` <- as.factor(datos$`¿Hace AF?`)

# 2. Modelo de regresión lineal
modelo_lin <- lm(`Prom. Notas (1-7)` ~ `Uso Tel. (min)` + `Pickups/día` + `Tiempo Activo (min)` + Sexo,
                 data = datos)

summary(modelo_lin)
confint(modelo_lin)
anova(modelo_lin)

# 3. Figuras del modelo
# Figura 1: Tiempo de uso diario del celular vs. Promedio de notas
modelo_uso <- lm(`Prom. Notas (1-7)` ~ `Uso Tel. (min)`, data = datos)

plot(datos$`Uso Tel. (min)`, datos$`Prom. Notas (1-7)`,
     main = "Figura 1. Tiempo de Uso de Celular vs. Promedio de Notas",
     xlab = "Tiempo de Uso Diario del Celular (min/día)",
     ylab = "Promedio de Notas (1.0 - 7.0)",
     pch = 19, col = "steelblue")
abline(modelo_uso, col = "firebrick", lwd = 2)

# Figura 2: Pickups diarios vs. Promedio de notas
modelo_pickups <- lm(`Prom. Notas (1-7)` ~ `Pickups/día`, data = datos)

plot(datos$`Pickups/día`, datos$`Prom. Notas (1-7)`,
     main = "Figura 2. Pickups Diarios vs. Promedio de Notas",
     xlab = "Pickups Diarios (n°)",
     ylab = "Promedio de Notas (1.0 - 7.0)",
     pch = 19, col = "darkcyan")
abline(modelo_pickups, col = "darkorange", lwd = 2)

# Figura 3: Diagnóstico de residuos del modelo lineal
par(mfrow = c(2, 2))
plot(modelo_lin)
par(mfrow = c(1, 1))