##### ANOVA de feret y minferet ####
# Cambiamos el directorio de trabajo
# En la pestaña file
setwd("C:/Users/maite/OneDrive/Desktop/photosynq")

# Cargamos algunas funciones de Jose
source("paquetesyfunciones.R")

# Cargas los datos
#se le pone nombre al archivo de texto .txt con read.delim
datos = read_xlsx("analisis_relacion_feret_min.xlsx")

# Para ver la relacion enter los dos 
plot(datos$FeretMin, datos$Feret,
     xlab = "FeretMin (anchura)",
     ylab = "Feret (longitud)",
     main = "Relación entre longitud y anchura de hojas",
     pch = 19, col = "darkgreen")


# Para hacer la relación entre los dos parametros
datos$Relacion_Forma <- datos$Feret / datos$FeretMin


# ANOVA de una via al tener solo una variable (la relacion)
modelo_forma <- aov(Relacion_Forma ~ Variedad, data = datos)
summary(modelo_forma)

# Normalidad
shapiro.test(residuals(modelo_forma))

# Homogeneidad
library(car)
leveneTest(Relacion_Forma  ~ Variedad, data = datos)

# Si no se cumple 
kruskal.test(Relacion_Forma  ~ Variedad, data = datos)


# Las letras
install.packages("FSA")           # para dunnTest
install.packages("multcompView")
library(FSA)
library(multcompView)

# Post-hoc de Dunn
dunn <- dunnTest(Relacion_Forma ~ Variedad, data = datos, method = "bonferroni")
pvals <- dunn$res[, c("Comparison", "P.adj")]
library(tidyr)
library(dplyr)
pval_matrix <- matrix(1, nrow = length(unique(datos$Variedad)), ncol = length(unique(datos$Variedad)))
rownames(pval_matrix) <- colnames(pval_matrix) <- sort(unique(datos$Variedad))
for (i in 1:nrow(pvals)) {
  grupos <- unlist(strsplit(pvals$Comparison[i], " - "))
  pval_matrix[grupos[1], grupos[2]] <- pvals$P.adj[i]
  pval_matrix[grupos[2], grupos[1]] <- pvals$P.adj[i]
}
letras <- multcompView::multcompLetters(pval_matrix, threshold = 0.05)
print(letras$Letters)





















