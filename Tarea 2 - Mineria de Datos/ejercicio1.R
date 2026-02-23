setwd("~/Escritorio/UNIVERSIDAD/Tarea2/")
#   Obteniendo el dataset
datos <- read.csv("breast-cancer-wisconsin.txt",header=TRUE)

#ias, y depurando el dataset
#   Eliminamos la variable sample.code.numb   Limpiando los errores, las inconsistencer por ser un identificador
datos$sample.code.number = NULL
#   Primero cambiamos la clase por valores booleanos, 0 para benigno, 1 para maligno
datos['Class'] <- ifelse(datos['Class']==2,'0','1')
#   Observemos las propiedades del conjunto de datos
summary(datos)
#   Encontramos que la columna Bare.Nuclei nos muestra numeros de incidencias y
#   no la informacion estadistica. Exploremos mas a fondo la variable.
summary(datos$Bare.Nuclei)
#   Hay 16 elementos que no conocemos, es decir, informacion faltante.
#   Como es un atributo numerico podemos usar la media para esos valores sin que
#   afecte el dataset
datos$Bare.Nuclei <- as.character(datos$Bare.Nuclei)
datos$Bare.Nuclei[datos$Bare.Nuclei=='?'] <- NA
datos$Bare.Nuclei <- as.integer(datos$Bare.Nuclei)
datos$Bare.Nuclei[is.na(datos$Bare.Nuclei)] <- mean(datos$Bare.Nuclei,na.rm = TRUE)
# Colocamos los datos booleanos como corresponde
datos$Class <- as.numeric(datos$Class)

#   Cambiado las no apariciones de datos, podemos comenzar a realizar el analisis 
#   del dataset

library(FactoMineR)
datos.pca <- PCA(datos)

hist(datos$Clump.Thikness)
hist(datos$Uniformity.of.Cell.Size)
hist(datos$Uniformity.of.Cell.Shape)
hist(datos$Marginal.Adhesion)
hist(datos$Single.Epithelial.Cell.Size)
hist(datos$Bare.Nuclei)
hist(datos$Bland.Chomatin)
hist(datos$Normal.Nucleoli)
hist(datos$Mitoses)

plot(datos)

#   Realizando el proceso de generacion de un modelo

#   importando las librerias necesarias
library("e1071")
library("rpart")
library("rpart.plot")

#   Ahora usemos un par de modelos distintos para generar un modelo
#   Usando Maquinas de soporte vectorial
modelo_svm <- svm(Class ~ .,data = datos,kernel="radial")
prediccion_svm <- predict(modelo_svm,datos[,-10])
prediccion_svm <- ifelse(prediccion_svm<0.5,0,1)
matriz_conf_svm <- table(prediccion = prediccion_svm, verdad = datos[,10])
matriz_conf_svm

#   Usando Arboles de decision
modelo_arbol <- rpart(Class ~ ., data = datos, method = "class")
rpart.plot(modelo_arbol)
prediccion_arbol <- predict(modelo_arbol,datos[,-10])
prediccion_arbol <- ifelse(prediccion_arbol<0.5,0,1)
matriz_conf_arbol <- table(prediccion = prediccion_arbol[,2],verdad=datos[,10])
matriz_conf_arbol


#   Usando Reglas de asociacion
library(arules)
library(arulesViz)
# Transforma  data.frame en transaccional
datos$Clump.Thikness <- as.factor(datos$Clump.Thikness)
datos$Uniformity.of.Cell.Size <- as.factor(datos$Uniformity.of.Cell.Size)
datos$Uniformity.of.Cell.Shape <- as.factor(datos$Uniformity.of.Cell.Shape)
datos$Marginal.Adhesion <- as.factor(datos$Marginal.Adhesion)
datos$Single.Epithelial.Cell.Size <- as.factor(datos$Single.Epithelial.Cell.Size)
datos$Bare.Nuclei <- as.factor(datos$Bare.Nuclei)
datos$Normal.Nucleoli <- as.factor(datos$Normal.Nucleoli)
datos$Mitoses <- as.factor(datos$Mitoses)
datos$Bland.Chomatin <- as.factor(datos$Bland.Chomatin)
datos$Class <- as.factor(datos$Class)
trx <- datos
trx <- as(trx,"transactions") # convierte datos en transacciones

reglas <- apriori(trx,parameter=list(support=0.35, confidence = 0.7,minlen=2))
inspect(reglas)

