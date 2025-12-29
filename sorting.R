library(readxl)
sorting_ok <- read_excel("sorting_ok.xlsx")
library(tidyverse)

df <- sorting_ok %>%
  column_to_rownames(var = colnames(sorting_ok)[1])
df$Tratamiento<-as.factor(df$Tratamiento)
library(SensoMineR)
res.fast <- fast(df,sep.words=";",graph=FALSE)
names(res.fast)
plot.fast(res.fast,choix="ind",
          invisible="var", 
          habillage="Tratamiento",
          ellipses = TRUE )



sorting_ok <- read_excel("sorting_pr.xlsx")
library(tidyverse)

df <- sorting_ok %>%
  column_to_rownames(var = colnames(sorting_ok)[1])
df$Tratamiento<-as.factor(df$Tratamiento)
library(SensoMineR)
res.fast <- fast(df,sep.words=";")
names(res.fast)
plot.fast(res.fast,
          invisible="var", 
          ellipses = TRUE )





############
# ================== PAQUETES ==================
library(readxl)
library(tidyverse)
library(SensoMineR)
library(FactoMineR)   # viene con SensoMineR como dependencia
library(factoextra)   # para graficar con elipses de grupo

# ================== DATOS ==================
sorting_ok <- read_excel("sorting_ok.xlsx")

# fast() necesita solo los datos de sorting:
# filas = productos, columnas = consumidores/panelistas (P1, P2, ...)
# Dejamos "producto" como nombre de fila y sacamos "Tratamiento" de la tabla de fast
df_fast <- sorting_ok %>%
  select(-Tratamiento) %>%              # sacamos Tratamiento de la tabla de fast
  column_to_rownames("producto")        # primera columna (producto) -> rownames

# Vector de Tratamiento (uno por producto, en el mismo orden que las filas)
trat <- sorting_ok$Tratamiento
trat <- as.factor(trat)

# ================== FAST ==================
res.fast <- fast(df_fast, sep.words = ";", graph = FALSE)

# ================== GRÁFICO CON ELIPSES POR TRATAMIENTO ==================
fviz_mca_ind(
  res.fast$acm,
  habillage     = trat,      # colorear y agrupar por Tratamiento
  addEllipses   = TRUE,      # dibuja elipses de confianza por grupo
  ellipse.level = 0.95,   
  ellipse.type = "confidence",# nivel de confianza (puedes cambiar a 0.90, 0.80, etc.)
  geom          = "point",   # mostrar puntos
  label         = "all",     # que se vean los nombres de los productos
  repel         = TRUE       # que las etiquetas no se pisen
) +
  ggtitle("Sorting FAST - Productos agrupados por Tratamiento")
