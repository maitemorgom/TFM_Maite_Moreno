##### ANALISIS DE CORRELACION ####
# Cambiamos el directorio de trabajo
# En la pestaña file
setwd("C:/Users/maite/OneDrive/Desktop/photosynq")

# Cargamos algunas funciones de Jose
source("paquetesyfunciones.R")
library(corrplot)


# Cargas los datos
#se le pone nombre al archivo de texto .txt con read.delim
datos = read_xlsx("PCA_inv.xlsx")

#Filtra las variables que quieres usar
datos_numericos <- datos[, c("Phi2",
                             "FvP_over_FmP", "PhiNO", "PhiNPQ")]


# Matriz de correlación
cor_mat <- cor(datos_numericos, use = "complete.obs", method = "pearson")


# Visualización
png("correlacion_esferas_lower.png", width = 1200, height = 900, res = 150)

corrplot(
  cor_mat,
  method        = "circle",     # círculos, área ∝ |r|
  type          = "lower",      # solo mitad inferior
  tl.col        = "black",      # etiquetas en negro
  tl.srt        = 45,           # rotar etiquetas 45°
  diag          = FALSE,        # no dibujar la diagonal
  number.cex    = 0.7           # tamaño de texto de r
)

dev.off()








