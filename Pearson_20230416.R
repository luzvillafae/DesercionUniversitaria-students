
library(FactoMineR)
library(ggplot2)
library(FactoClass)
library(factoextra)
library(Rcpp)
library(broom)
library(pander)
library(corrplot)
library(gridExtra)
library(readr)

#install.packages(psych)
library(psych)

#basered <- read_csv("LUZ/PICE/base_contodos_a.csv")
basered <- read_csv("LUZ/PICE/1-BASE_para_r_715.csv")

#Grafico de Pearson, recordar AGRANDAR la parte de graficos, sino sale ERROR
corPlot(basered[, 1:11], 
        min.length = 8,
        cex = 1.25,
        stars = FALSE) 

#para mostrar solo algunas letras min.length = 3
#para que los valores cambien de tamaño segun el valor cex = 1.25
#si no quiero que cambien de tamaño  cex = 1.0

corPlot(basered[, 1:11],
        cex = 1.10)

