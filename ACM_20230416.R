
#install.packages("FactoMineR")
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

basered <- read_csv("LUZ/PICE/base_ACM_a.csv")
DatosInicial <- subset(basered, select = c("genero", 
                                           "provincia_naci", 
                                           "Nivel_estudios_padre", 
                                           "Nivel_estudios_madre",
                                           "Jurisdicción",
                                           "Sector",
                                           "Ámbito",
                                           "cantmat_rend",
                                           "cantmat_ap" ) )

EduMad <- DatosInicial$Nivel_estudios_madre
EduPad <- DatosInicial$Nivel_estudios_padre
Sexo <- DatosInicial$genero
Ambito <- DatosInicial$Ámbito
ProNac <- DatosInicial$provincia_naci
Juri <- DatosInicial$Jurisdicción
Sec <- DatosInicial$Sector
MatRend <- as.factor(DatosInicial$cantmat_rend)
MatAp <- as.factor(DatosInicial$cantmat_ap)
#Edad <- as.factor(DatosInicial$age)


# Calcular los porcentajes
prop_EduMad <- prop.table(table(EduMad)) * 100

# Crear el gráfico de barras con los porcentajes
ggplot(data.frame(EduMad = factor(names(prop_EduMad)), Porcentaje = prop_EduMad), aes(x = EduMad, y = Porcentaje)) +
  geom_bar(stat = "identity", fill = "#DDB4EB") +
  geom_text(aes(label = paste0(Porcentaje, "%"), y = Porcentaje + 2)) +
  labs(title = "Porcentaje de nivel de estudios de la madre",
       x = "Nivel de estudios de la madre",
       y = "Porcentaje")



Datos <- cbind(EduMad,EduPad,Sexo)
Datos[,1:3] <- NULL

summary(Datos)

Datos_df <- data.frame(Datos)
summary(Datos_df)

F1<-ggplot(Datos_df, aes(x = EduMad)) + geom_bar(fill= "#DDB4EB")
F2<-ggplot(Datos_df, aes(x = EduPad)) + geom_bar(fill= "#FFD4A5")
F3<-ggplot(Datos_df, aes(x = Sexo)) + geom_bar(fill= "#41894A")
F4<-ggplot(Datos_df, aes(x = ProNac)) + geom_bar(fill= "#FFEC28")
F5 <- grid.arrange(F1,F2,F3,F4, nrow = 2)
print(F1)
print(F2)
print(F3)
print(F4)

#analsiis de correspondencia multiple (ACM)
uni.mca <- MCA(Datos, graph = FALSE)
print(uni.mca)
#algo de los... eigenvalores o Varianzas
eigenval <- get_eigenvalue(uni.mca)
pander(head(eigenval))

fviz_screeplot(uni.mca, addlabels = TRUE, ylim = c(0, 15)) + geom_hline(yintercept = 7.14, linetype = 2, color = "red")

fviz_mca_biplot(uni.mca, repel = TRUE, 
                ggtheme = theme_grey())+labs(
                  title ="           Representación simultanea de los individuos y las categorías")
# Verificar que Datos es una matriz con al menos dos dimensiones
if (!is.matrix(Datos) | prod(dim(Datos)) < 2) {
  stop("Datos debe ser una matriz con al menos dos dimensiones.")
}

var <- get_mca_var(uni.mca)
var

fviz_mca_var(uni.mca, choice = "mca.cor",
             repel = TRUE,
             ggtheme = theme_grey())

pander(head(round(var$coord, 2), 15))

fviz_mca_var(uni.mca, col.var = "purple", shape.var = 10, repel = TRUE,
             ggtheme = theme_grey())+labs(title = "                     Nube de puntos de las Modalidades/Categorías")

corrplot(var$cos2, is.corr = FALSE)

corrplot(Datos_df, is.corr = FALSE)

#Para individuos
est <- get_mca_ind(uni.mca)
est
#Coordinadas de los puntos de columnas
pander(head(est$coord))
#Calidad de representación
pander(head(est$cos2))
#Contribuciones.
pander(head(est$contrib))
#Ahora vamos a visualizar únicamente los individuos coloréandolos en base de sus valores de Cos2 (calidad de representación).
fviz_mca_ind(uni.mca, col.ind = "cos2",
             gradient.cols= c("blue", "white", "red"),
             repel = TRUE,
             ggtheme = theme_grey())


tail(est$contrib)
fviz_cos2 (uni.mca, choice = "ind", axes = 1:2, top = 50)+labs(title = "                          Cos2 de los individuos para las Dimensiónes 1-2")

fviz_mca_ind(uni.mca,
             label = "none",
             habillage = Sexo,
             pallette = c("#CCCCFF", "#F08080"),
             addEllipses = TRUE,
             ggtheme = theme_grey())

fviz_ellipses(uni.mca, 1:4, 
              geom = "point")