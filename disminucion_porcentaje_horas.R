# ─────────────────────────────────────────────────────────────
#  ANALIZAR DIFERENCIAS ENTRE VARIEDADES (TRATAMIENTO)
#        – HORA POR HORA –           PhotosynQ
#      Datos: tupper_PCA.xlsx  (0‑24‑48 h)
# ─────────────────────────────────────────────────────────────

setwd("C:/Users/maite/OneDrive/Desktop/photosynq")   # ajusta a tu ruta

## 1. PAQUETES --------------------------------------------------------------
if (!requireNamespace("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, readxl, rstatix, ggpubr, multcompView)

## 2. CARGAR DATOS ----------------------------------------------------------
archivo <- "datos_photosynq_tupper.P.xlsx"          # nuevo archivo
datos   <- read_excel(archivo) %>% 
  mutate(
    Horas    = factor(Horas),                     # 0‑24‑48
    Variedad = factor(Variedad),
    PlantID  = interaction(Variedad, Muestra, drop = TRUE)
  ) %>% 
  filter(str_detect(Variedad, "_T$"),              # solo tratamientos
         Horas %in% c("0", "24", "48"))           # horas de interés

## 3. VARIABLES A ANALIZAR --------------------------------------------------
vars <- c("Peso.C", "FvP_over_FmP.C", "Phi2.C", "PhiNO.C", "PhiNPQ.C")

## 4. FUNCIÓN DE ANÁLISIS HORA‑A‑HORA --------------------------------------
analiza_hora <- function(df, var, hr){
  
  ## --- 1. Filtrado de hora y NA ------------------------------------------
  tmp <- df %>% 
    filter(Horas == hr) %>% 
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
  
  ## --- 5. Letras de comparación múltiple ---------------------------------
  if (nrow(posthoc) > 0){
    if (!"p.adj" %in% names(posthoc)) posthoc$p.adj <- posthoc$p
    pvec <- posthoc$p.adj
    names(pvec) <- paste(posthoc$group1, posthoc$group2, sep = "-")
    cld <- multcompLetters(pvec, threshold = 0.05)$Letters
    letras <- tibble(Variedad = names(cld), letra = cld)
  } else {
    letras <- tibble(Variedad = character(), letra = character())
  }
  
  ## --- 6. Gráfico ---------------------------------------------------------
  graf <- ggboxplot(tmp, x = "Variedad", y = var,
                    color = "Variedad", add = "mean_sd",
                    palette = "npg") +
    labs(title    = paste(var, "- Hora", hr),
         subtitle = metodo) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  if (nrow(letras) > 0){
    posiciones <- tmp %>% 
      group_by(Variedad) %>% 
      summarise(pos = max(.data[[var]], na.rm = TRUE) * 1.08,
                .groups = "drop")
    graf <- graf +
      geom_text(data = left_join(letras, posiciones, by = "Variedad"),
                aes(x = Variedad, y = pos, label = letra),
                size = 5, vjust = 0)
  }
  
  ## --- 7. Salida ----------------------------------------------------------
  list(global = global, posthoc = posthoc, plot = graf)
}

## 5. BUCLE PRINCIPAL --------------------------------------------------------
datos$Horas <- droplevels(datos$Horas)   # limpia niveles no usados
resultados <- list()

library(glue)

for (v in vars){
  for (hr in levels(datos$Horas)){
    tmp <- datos %>% filter(Horas == hr, !is.na(.data[[v]]))
    ng  <- n_distinct(tmp$Variedad)
    
    if (ng < 2){
      message(glue("⚠️  Se omite {v} a {hr} h: solo {ng} grupo(s) con datos."))
      next   # pasa a la siguiente iteración
    }
    
    res <- analiza_hora(datos, v, hr)
    
    write_csv(res$global,  sprintf("%s_hr%s_global.csv",  v, hr))
    write_csv(res$posthoc, sprintf("%s_hr%s_posthoc.csv", v, hr))
    ggsave(sprintf("%s_hr%s_boxplot.png", v, hr),
           res$plot, width = 6, height = 4, dpi = 300)
    
    resultados[[paste(v, hr, sep = "_")]] <- res
  }
}

## 6. RESUMEN RÁPIDO EN CONSOLA ---------------------------------------------
map(resultados, "global")     # p‑values globales por hora y variable




# ────────────────────────────────────────────────────────────────
#  RESUMEN DE MEDIAS Y DESVIACIONES TÍPICAS POR HORA
#  (y opcionalmente por Variedad)
# ────────────────────────────────────────────────────────────────

## 0. Paquetes --------------------------------------------------------------
if (!requireNamespace("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, readxl)

## 1. Cargar datos  (ajusta la ruta si lo necesitas) ------------------------
archivo <- "datos_photosynq_invernadero.P.xlsx"
datos   <- read_excel(archivo) %>% 
  mutate(
    Semana    = factor(Semana),
    Variedad = factor(Variedad)
  )

## 2. Variables a resumir ---------------------------------------------------
vars <- c("FvP_over_FmP.C", "Phi2.C", "PhiNO.C", "PhiNPQ.C")

# --------------------------------------------------------------------------
#   B) Medias y SD por HORA × VARIEDAD
# --------------------------------------------------------------------------
resumen_semana_var <- datos %>% 
  group_by(Semana, Variedad) %>% 
  summarise(
    across(all_of(vars),
           list(media = ~mean(.x, na.rm = TRUE),
                sd    = ~sd(.x,   na.rm = TRUE)),
           .names = "{.col}_{.fn}"),
    n = n(),                       # tamaño muestral por grupo
    .groups = "drop"
  )

write_csv(resumen_semana_var, "resumen_medias_sd_por_semana_variedad.csv")



