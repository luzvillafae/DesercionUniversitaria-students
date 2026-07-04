
library(NbClust)
library(cluster)
library(ggplot2)
library(factoextra)
library(readr)


#nueva base_1 intento con todos (715 obs)
basered <- read_csv("LUZ/PICE/1-BASE_para_r_715.csv")
#View(basered)

#nueva base_1 intento con no-desert (394 obs)
basered <- read_csv("LUZ/PICE/1-BASE_para_r_394.csv")
#View(basered)

#detectar outliers
mean<-colMeans(basered)
Sx<-cov(basered)
D2<-mahalanobis(basered, mean, Sx, inverted = FALSE)
print(D2)
pchisq(D2, df=7, lower.tail= FALSE)
qchisq(.99, df= 7)

# Como existen diferencias en las escalas de las variables, debemos escalar las mismas
basered.esc <- scale(basered, center = TRUE, scale = TRUE)

#Obtenemos la matriz de distancias
dist <- hclust(d = dist(x = basered.esc, method = "euclidean"), method = "complete")
res.dist <- get_dist(basered.esc, stand = TRUE, method = "euclidean")
fviz_dist(res.dist, gradient = list(low = "#00AFBB", mid = "white", high = "white"))

matriz.dis.euclid<-dist(basered.esc,method="euclidean",diag=TRUE)
round(print(matriz.dis.euclid),2)

#Analizamos el n?mero ?ptimo de clusters
library(ggplot2)
library(factoextra)
fviz_nbclust(x = basered.esc, FUNcluster = kmeans, method = "wss", k.max = 15, 
             diss = get_dist(basered.esc, method = "euclidean"), nstart = 50)

fviz_nbclust(x = basered.esc, FUNcluster = kmeans, method = "gap_stat", k.max = 15, 
             diss = get_dist(basered.esc, method = "euclidean"), nstart = 50)

fviz_nbclust(x = basered.esc, FUNcluster = kmeans, method = "silhouette", k.max = 15, 
             diss = get_dist(basered.esc, method = "euclidean"), nstart = 50)

#Pedimos los indicadores para un an?lisis jer?rquico con distancia eucl?dea y m?todo de ward
library(NbClust)
#---------Apartir de aqui no me anda
res<-NbClust(basered.esc, distance = "euclidean", min.nc=2, max.nc=8, method = "ward.D2", index = "alllong")

res$All.index
res$Best.nc
res$Best.partition
fviz_nbclust(res)
#---------Hasta aqui es el error

#Realizamos un dendograma
fviz_dend(x = dist, k = 3, cex = 0.6) +  geom_hline(yintercept = 4, linetype = "dashed") +  labs(title = "clustering", subtitle = "Distancia eucl?dea, K=4")
fviz_dend(dist, cex = 0.8, k=4,
          rect = TRUE,  
          k_colors = "jco",
          rect_border = "jco", 
          rect_fill = TRUE, 
          horiz = FALSE)

#Probamos otro tipo de dendograma
library(igraph)
fviz_dend(dist, cex = 0.8, lwd = 0.8, k = 3,
          rect = TRUE,
          k_colors = "jco",
          rect_border = "jco",
          rect_fill = TRUE,
          type = "phylogenic")

fviz_dend(dist, cex = 0.8, lwd = 0.8, k = 4,
          rect = TRUE,
          k_colors = "jco",
          rect_border = "jco",
          rect_fill = TRUE,
          type = "circular")

# Seleccionamos al azar K Centroides en la base de datos normalizada. 
# Para obtener los mismos resultados cuantas veces se reproduzca tenemos que 
# usar una semilla de numeros aleatorios 
# para K = 4 y asignaciones aletarioas nstart = 50
set.seed(123)
km.res <- kmeans(basered.esc, 2, nstart = 25)
print(km.res)
fviz_cluster(km.res, data = basered.esc, ellipse.type = "convex")

#Otra visualizaci?n
fviz_cluster(object = km.res, data = basered.esc, show.clust.cent = TRUE,
             ellipse.type = "euclid", star.plot = TRUE, repel = TRUE) +
  labs(title = "Resultados clustering K-means") +
  theme_bw() +
  theme(legend.position = "none")
#
# Calculamos la media de cada variable por cluster utilizando los datos orginaleslibrary(dplyr)
A<-aggregate(basered, by = list(km.res$cluster), FUN = mean)
print(A)

#cantidad de observaciones en cada grupo
grupo_counts <- table(km.res$cluster)
print(grupo_counts)