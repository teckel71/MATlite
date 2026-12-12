## =============================================================================
## R-Stars Lite. Capítulo 5. Análisis clúster jerárquico (Ward).
## (Equivale a "cluster_rstars.R" de R-Stars: La Guía, capítulo 7)
## =============================================================================

# Limpiando el Global Environment
rm(list = ls())

# Cargando el paquete de la asignatura
library(MATlite)

## DATOS -----------------------------------------------------------------------

# Importando datos y seleccionando las variables clasificadoras
interestelar_25 <- lite_importa("interestelar_25.xlsx")
seleccion <- interestelar_25 %>% select(IDIVERSE, IFIDE, IDIG)
lite_resumen(seleccion)

# Valores ausentes
seleccion <- lite_na(seleccion, accion = "eliminar")

# Outliers: solo se documentan (no se eliminan)
lite_outliers(seleccion,
              titulo    = "DISTANCIA DE MAHALANOBIS",
              subtitulo = "IDIVERSE, IFIDE, IDIG. Empresas TMI.")

## FASE 1. EXPLORACIÓN ---------------------------------------------------------

exploracion <- lite_cluster_ward(seleccion)
exploracion                  # todo junto

exploracion$distancias       # matriz de distancias
exploracion$dendrograma      # dendrograma
exploracion$silueta          # número de grupos sugerido (silueta)

## FASE 2. RESULTADOS CON EL NÚMERO DE GRUPOS DECIDIDO -------------------------

grupos <- lite_cluster_ward(seleccion, k = 5, subtitulo_graficos = "Empresas TMI.")
grupos                       # todo junto

grupos$dendrograma           # dendrograma con los grupos
grupos$centroides            # medias de cada grupo
grupos$graficos_centroides   # gráficos de medias
grupos$composicion           # empresas de cada grupo
grupos$dispersion            # gráficos de dispersión por pares de variables

# Data frame con el grupo de cada empresa
seleccion_grupos <- grupos$datos

# Fin del script :)
