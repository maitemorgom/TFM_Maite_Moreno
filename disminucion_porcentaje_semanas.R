##### ANALIZAR 4 VARIEDADES EN SEMANAS 2‑3‑4 ####
# Cambiamos el directorio de trabajo
# En la pestaña file
setwd("C:/Users/maite/OneDrive/Desktop/photosynq")

# Cargamos algunas funciones de Jose
source("paquetesyfunciones.R")
library(tidyverse)   # dplyr, ggplot2, tidyr…
library(rstatix)     # ANOVA y comparaciones
library(readr)       # lectura rápida CSV

datos = read_xlsx("photosynq_inv.P.xlsx")


# ─────────────────────────────────────────────────────
#  ANALIZAR DIFERENCIAS ENTRE VARIEDADES (TRATAMIENTO)
#  – SEMANA POR SEMANA –     PhotosynQ
# ─────────────────────────────────────────────────────

setwd("C:/Users/maite/OneDrive/Desktop/photosynq")
## 1. PAQUETES --------------------------------------------------------------
if (!requireNamespace("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, readxl, rstatix, ggpubr)  # instala y carga

## 2. CARGAR DATOS ----------------------------------------------------------
archivo <- "datos_photosynq_invernadero.P.xlsx"        # ajusta si está en otra carpeta
datos   <- read_excel(archivo) %>% 
  mutate(
    Semana   = factor(Semana),
    # Solo queremos tratamiento: nombres que acaben en "_T"
    Variedad = factor(Variedad),
    PlantID  = interaction(Variedad, Muestra, drop = TRUE)
  ) %>% 
  filter(str_detect(Variedad, "_T$"),
         Semana %in% c("2", "3", "4"))      # semanas de interés

## 3. VARIABLES A ANALIZAR --------------------------------------------------
vars <- c("FvP_over_FmP", "Phi2", "PhiNO", "PhiNPQ")


## 4. FUNCIÓN DE ANÁLISIS SEMANA‑A‑SEMANA -----------------------------------

# Necesitarás este paquete para las letras de grupos
if (!requireNamespace("multcompView")) install.packages("multcompView")
library(multcompView)

analiza_semana <- function(df, var, wk){
  
  ## --- 1. Filtrado de semana y NA ----------------------------------------
  tmp <- df %>% 
    filter(Semana == wk) %>% 
    drop_na(!!sym(var))
  
  ## --- 2. Chequeo de tamaños ---------------------------------------------
  grup_n <- tmp %>% count(Variedad)
  enough <- all(grup_n$n >= 3)      # ≥3 obs por grupo
  
  ## --- 3. Normalidad y homogeneidad --------------------------------------
  p_norm <- if (enough) {
    tryCatch({
      tmp %>% 
        group_by(Variedad) %>% 
        shapiro_test(!!sym(var)) %>% 
        pull(p) %>% min(na.rm = TRUE)
    }, error = function(e) 0)
  } else 0
  
  p_levene <- tryCatch({
    levene_test(tmp, as.formula(paste(var, "~ Variedad"))) %>% 
      pull(p)
  }, error = function(e) 0)
  
  ## --- 4. Test global y post‑hoc -----------------------------------------
  if (p_norm > .05 & p_levene > .05){
    
    global  <- tmp %>% anova_test(as.formula(paste(var, "~ Variedad")))
    posthoc <- tmp %>% tukey_hsd(as.formula(paste(var, "~ Variedad")))
    metodo  <- "ANOVA + Tukey"
    
  } else {
    
    global  <- tmp %>% kruskal_test(as.formula(paste(var, "~ Variedad")))
    posthoc <- tmp %>% dunn_test(as.formula(paste(var, "~ Variedad")),
                                 p.adjust.method = "bonferroni")
    metodo  <- "Kruskal–Wallis + Dunn"
  }
  
  ## --- 5. Cálculo de letras ------------------------------------------------
  # multcompLetters necesita un vector de p‑values nombrado con "A‑B"
  if (nrow(posthoc) > 0){
    # Asegúrate de tener una columna 'p.adj'; si no, crea a partir de 'p'
    if (!"p.adj" %in% names(posthoc)) posthoc$p.adj <- posthoc$p
    
    # Vector con nombres "grupo1‑grupo2"
    pvec <- posthoc$p.adj
    names(pvec) <- paste(posthoc$group1, posthoc$group2, sep = "-")
    
    cld <- multcompLetters(pvec, threshold = 0.05)$Letters
    letras <- tibble(
      Variedad = names(cld),
      letra    = cld
    )
  } else {
    letras <- tibble(Variedad = character(), letra = character())
  }
  
  ## --- 6. Gráfico ---------------------------------------------------------
  graf <- ggboxplot(tmp, x = "Variedad", y = var,
                    color = "Variedad", add = "mean_sd",
                    palette = "npg") +
    labs(title = paste(var, "- Semana", wk),
         subtitle = metodo) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  # Añadir las letras sobre cada caja
  if (nrow(letras) > 0){
    posiciones <- tmp %>% 
      group_by(Variedad) %>% 
      summarise(pos = max(.data[[var]], na.rm = TRUE) * 1.08,
                .groups = "drop")
    
    letras_plot <- left_join(letras, posiciones, by = "Variedad")
    
    graf <- graf +
      geom_text(data = letras_plot,
                aes(x = Variedad, y = pos, label = letra),
                size = 5, vjust = 0)
  }
  
  ## --- 7. Salida -----------------------------------------------------------
  list(
    global  = global,
    posthoc = posthoc,
    plot    = graf
  )
}



  
## 5. BUCLE PRINCIPAL --------------------------------------------------------
datos <- datos %>% 
  mutate(Semana = factor(Semana))  # ya lo tienes
# Elimina niveles no usados
datos$Semana <- droplevels(datos$Semana)

resultados <- list()

for (v in vars){
  for (wk in levels(datos$Semana)){
    res <- analiza_semana(datos, v, wk)
    
    write_csv(res$global,  sprintf("%s_sem%s_global.csv",  v, wk))
    write_csv(res$posthoc, sprintf("%s_sem%s_posthoc.csv", v, wk))
    ggsave(sprintf("%s_sem%s_boxplot.png", v, wk),
           res$plot, width = 6, height = 4, dpi = 300)
    
    resultados[[paste(v, wk, sep = "_")]] <- res
  }
}

## 6. RESUMEN RÁPIDO EN CONSOLA ---------------------------------------------
map(resultados, "global")   # Ver p‑values globales dentro de R



getwd()

levels(datos$Semana)
summary(datos)


