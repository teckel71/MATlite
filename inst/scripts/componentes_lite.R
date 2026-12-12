## =============================================================================
## R-Stars Lite. Capítulo 4. Componentes principales.
## (Equivale a "componentes_rstars.R" de R-Stars: La Guía, capítulo 6)
## =============================================================================

# Limpiando el Global Environment
rm(list = ls())

# Cargando el paquete de la asignatura
library(MATlite)

## DATOS -----------------------------------------------------------------------

# Importando datos y seleccionando las variables del análisis
interestelar_100 <- lite_importa("interestelar_100.xlsx")
seleccion <- interestelar_100 %>% select(IDIVERSE, IFIDE, IDIG)
lite_resumen(seleccion)

# Valores ausentes: diagnóstico y eliminación
seleccion <- lite_na(seleccion, accion = "eliminar",
                     titulo    = "Indicadores: Diversificación, Fidelidad, Digitalización",
                     subtitulo = "Transporte de mercancías interestelar")

# Outliers (distancia de Mahalanobis): diagnóstico y eliminación
seleccion_so <- lite_outliers(seleccion, accion = "eliminar",
                              titulo    = "DISTANCIA DE MAHALANOBIS",
                              subtitulo = "IDIVERSE, IFIDE, IDIG. Empresas TMI.")

## CORRELACIONES ---------------------------------------------------------------

correlaciones <- lite_correlaciones(seleccion_so,
                                    titulo = "Matriz de Correlación sin outliers")
correlaciones$grafico     # matriz de correlaciones

## COMPONENTES PRINCIPALES -----------------------------------------------------

componentes <- lite_acp(seleccion_so, subtitulo = "Empresas TMI")
componentes               # todo junto

componentes$kmo           # adecuación muestral (KMO y MSA)
componentes$varianza      # varianza explicada
componentes$cargas        # cargas
componentes$retencion     # cuántas componentes retener (autovalor > 1)

## PUNTUACIONES (SCORES) Y RANKING ---------------------------------------------

# Ranking de las empresas sin outliers
ranking <- lite_acp_ranking(componentes)
ranking$ranking           # las 10 primeras
ranking$grafico           # gráfico del ranking

# Puntuando también a los outliers
ranking_todas <- lite_acp_ranking(componentes, datos = seleccion)
ranking_todas$ranking

## EFECTO DE LOS OUTLIERS ------------------------------------------------------

# Componentes calculadas CON los outliers
componentes2 <- lite_acp(seleccion, subtitulo = "Empresas TMI (con outliers)")
ranking2 <- lite_acp_ranking(componentes2)
ranking2$ranking

# Fin del script :)
