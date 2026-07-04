
# Carga los datos desde el archivo CSV
#datos <- read.csv("base2019_listoparaR.csv")
#head(datos)
#str(datos)

library(NbClust)
library(cluster)
library(ggplot2)
library(factoextra)

#----- CPA
#Respues del chat GPT sobre como crear un PCA
basered <- read.csv("LUZ/PICE/base_contodos_a.csv")
data_num <- basered[, 1:12]
data_std <- scale(data_num)
pca <- prcomp(data_std)
summary(pca)
plot(pca, type = "l")
