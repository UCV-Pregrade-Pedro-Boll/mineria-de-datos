library("scatterplot3d")
library("rgl")
#sudo apt-get install r-cran-rgl

df <- t(data.frame(c(1,2,1,3,6,4,5,4),
                   c(1,3,5,3,5,2,1,4),
                   c(1,1,3,4,1,5,3,3)
                   ))
colnames(df) <- c("1","2","3","4","5","6","7","8")
row.names(df) <- c("X","Y","Z")

plot(df)

clusters <- kmeans(df,centers=matrix(c(2,3,1,4,2,5),ncol=3),iter.max = 3)

clusters
clusters$cluster
clusters$centers
clusters$totss  # Inercia Total

clusters$tot.withinss  # Inercia Intra-clases
clusters$betweenss  # inercia Inter-clases
# Verificación del Teorema de Fisher
clusters$totss == clusters$tot.withinss + clusters$betweenss
clusters$size  # Tamaño de las clases

plot(df, pch = 19)
points(clusters$centers, pch =19, col = "blue", cex = 2)
points(df, col = clusters$cluster, pch = 19)

scatterplot3d(df, pch = 19)
points(clusters$centers, pch =19, col = "blue", cex = 2)
points(df, col = clusters$cluster, pch = 19)


################################################################################

df2 <- data.frame(c(1,2,1,3,6,4,5,4),
                   c(1,3,5,3,5,2,1,4),
                   c(1,1,3,4,1,5,3,3))

colnames(df2) <- c("X","Y","Z")
row.names(df2) <- c("1","2","3","4","5","6","7","8")

scatterplot3d(df2$X, df2$Y, df2$Z ,main="3D")

clusters2 <- kmeans(df2,centers=matrix(c(2,3,1,4,2,5),ncol=3),iter.max = 3)

clusters2
clusters2$cluster
clusters2$centers
clusters2$totss  # Inercia Total

clusters2$tot.withinss  # Inercia Intra-clases
clusters2$betweenss  # inercia Inter-clases
# Verificación del Teorema de Fisher
clusters2$totss == clusters2$tot.withinss + clusters2$betweenss
clusters2$size  # Tamaño de las clases

scatterplot3d(df2, pch = 19)
points(clusters2$centers, pch =19, col = "blue", cex = 2)
points(df2, col = clusters2$cluster, pch = 19)

plot3d(df2, pch= 19, size=3, col = clusters2$cluster)
points3d(clusters2$centers, pch =19, col = "blue", cex = 2)


