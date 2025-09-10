                                   ##### PCA ####
# Cambiamos el directorio de trabajo
# En la pestaña file
setwd("C:/Users/maite/OneDrive/Desktop/photosynq")

# Cargamos algunas funciones de Jose
source("paquetesyfunciones.R")
                                   
library(readxl)
library(missMDA)
library(ggplot2)
library(dplyr)                                  
                                   
# Cargas los datos
#se le pone nombre al archivo de texto .txt con read.delim
datos = read_xlsx("photosynq_inv.P.xlsx")


# Guarda Variedad aparte (antes de seleccionar sólo numéricas)
variedad <- datos$Variedad


# Selecciona solo variables numéricas para PCA
es_numerica          <- sapply(datos, is.numeric)
#    Paso 2: descarta las que terminan en ".P"
no_termina_en_P      <- !grepl("\\.P$", names(datos))
variables_numericas  <- names(datos)[es_numerica & no_termina_en_P]

datos_pca <- datos[, variables_numericas]


library(missMDA)
res.impute <- imputePCA(datos_pca, ncp = 2)
datos_completos <- res.impute$completeObs  # datos numéricos sin NAs



pca_resultado <- prcomp(datos_completos, scale. = TRUE)



pca_df <- as.data.frame(pca_resultado$x)
pca_df$Variedad <- variedad

### Punto de la media en el gráfico
centroides <- pca_df %>%                      # un df de 1 fila por Variedad
  group_by(Variedad) %>% 
  summarise(
    PC1 = mean(PC1, na.rm = TRUE),
    PC2 = mean(PC2, na.rm = TRUE),
    .groups = "drop"
  )


library(ggplot2)
png("pca_elipses_tupper2.png", width = 1200, height = 900, res = 150)

ggplot(pca_df, aes(x = PC1, y = PC2, color = Variedad)) +
  
  # puntos individuales
  geom_point(size = 3, alpha = 0.8) +
  
  # elipses al 95%
  stat_ellipse(type = "norm", level = 0.95, size = 1) +
  
  # ─── puntos medios (centroides) ───
  geom_point(
    data  = centroides,
    aes(x = PC1, y = PC2, color = Variedad),
    shape = 4,          # cruz “X”
    size  = 5,
    stroke = 1.3        # grosor de la cruz
  ) +
  
  theme_minimal() +
  labs(
    title = "PCA: PC1 vs PC2 con elipses y centroides por Variedad",
    x = paste0("PC1 (", round(summary(pca_resultado)$importance[2, 1] * 100, 1), "% varianza)"),
    y = paste0("PC2 (", round(summary(pca_resultado)$importance[2, 2] * 100, 1), "% varianza)")
  ) +
  theme(
    plot.title   = element_text(hjust = 0.5),
    legend.title = element_text(size = 10),
    legend.text  = element_text(size = 9)
  )

dev.off()



# ───────────────────────────────────────────────

# BIPLOT: Observaciones + variables


library(ggplot2)

# 1) Extrae las cargas (loadings) de las dos primeras PCs
loadings <- as.data.frame(pca_resultado$rotation[, 1:2])
loadings$Variable <- rownames(loadings)

# 2) Escala las flechas para que se vean mejor (ajusta si hace falta)
scale_factor <- 4
loadings$PC1 <- loadings$PC1 * scale_factor
loadings$PC2 <- loadings$PC2 * scale_factor

# 3) Crea la imagen
png("pca_biplot_variables_only.png", width = 1200, height = 900, res = 150)

ggplot(loadings, aes(x = 0, y = 0)) +
  # Flechas desde el origen
  geom_segment(aes(xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.25, "cm")),
               colour = "black", size = 0.8) +
  # Nombres de las variables (negro, letra pequeña)
  geom_text(aes(x = PC1, y = PC2, label = Variable),
            colour = "black", size = 3, hjust = 0.5, vjust = -0.8) +
  # Ejes mínimos y aspecto 1:1
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_vline(xintercept = 0, colour = "grey70") +
  coord_equal() +
  theme_minimal() +
  labs(
    title = "Biplot PCA – vectores de variables",
    x = paste0("PC1 (", round(summary(pca_resultado)$importance[2, 1] * 100, 1), "%)"),
    y = paste0("PC2 (", round(summary(pca_resultado)$importance[2, 2] * 100, 1), "%)")
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.title = element_text(size = 10),
    axis.text  = element_text(size = 9)
  )

dev.off()





---------------------------------------------------------
---------------------------------------------------------
#### PRUEBA CON FORMAS###
  
  ##### PCA ####
setwd("C:/Users/maite/OneDrive/Desktop/photosynq")

source("paquetesyfunciones.R")

library(readxl)
library(missMDA)
library(ggplot2)
library(dplyr)                                  

# Cargas los datos
datos = read_xlsx("PCA_inv.xlsx")

# Guarda Variedad y Grupo aparte
variedad <- datos$Variedad
grupo    <- datos$Grupo   # <<--- tu columna con "Control" o "Tratamiento"

# Selecciona solo variables numéricas para PCA
es_numerica          <- sapply(datos, is.numeric)
no_termina_en_P      <- !grepl("\\.P$", names(datos))
variables_numericas  <- names(datos)[es_numerica & no_termina_en_P]

datos_pca <- datos[, variables_numericas]

# Imputación de datos faltantes
res.impute <- imputePCA(datos_pca, ncp = 2)
datos_completos <- res.impute$completeObs

# PCA
pca_resultado <- prcomp(datos_completos, scale. = TRUE)

# Dataframe con scores + Variedad + Grupo
pca_df <- as.data.frame(pca_resultado$x)
pca_df$Variedad <- variedad
pca_df$Grupo    <- grupo

# Centroides por Variedad
centroides <- pca_df %>%
  group_by(Variedad, Grupo) %>% 
  summarise(
    PC1 = mean(PC1, na.rm = TRUE),
    PC2 = mean(PC2, na.rm = TRUE),
    .groups = "drop"
  )

# Gráfico PCA
png("pca_elipses_tupper2.png", width = 1200, height = 900, res = 150)

ggplot(pca_df, aes(x = PC1, y = PC2, color = Variedad, shape = Grupo)) +
  
  # puntos individuales
  geom_point(size = 3, alpha = 0.8) +
  
  # elipses al 95%
  stat_ellipse(type = "norm", level = 0.95, size = 1) +
  
  # centroides
  geom_point(
    data  = centroides,
    aes(x = PC1, y = PC2, color = Variedad, shape = Grupo),
    size  = 5,
    stroke = 1.3
  ) +
  
  # formas definidas: cuadrado para control, círculo para tratamiento
  scale_shape_manual(values = c("Control" = 15, "Tratamiento" = 16)) +
  
  theme_minimal() +
  labs(
    title = "PCA: PC1 vs PC2 con elipses y centroides por Variedad y Grupo",
    x = paste0("PC1 (", round(summary(pca_resultado)$importance[2, 1] * 100, 1), "% varianza)"),
    y = paste0("PC2 (", round(summary(pca_resultado)$importance[2, 2] * 100, 1), "% varianza)")
  ) +
  theme(
    plot.title   = element_text(hjust = 0.5),
    legend.title = element_text(size = 10),
    legend.text  = element_text(size = 9)
  )

dev.off()
  

