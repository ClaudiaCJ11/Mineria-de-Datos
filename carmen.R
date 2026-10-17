datos

# Selección de variables
# No trabajamos con output porque nuestro objetivo es más exploratorio
# No usamos simultáneamente latitud, longitug y pincode porque representan información redundante
# En ppio preferimos usar pincode pero como toma bastantes valores (un total de 77) vamos a probar con y sin
df <- datos %>% select(-c(latitude,longitude,pincode,output))
df2 <- datos %>% select(-c(latitude,longitude,output))
df2$pincode <- factor(df2$pincode)


# Lo primero es elegir una matriz de distancias
# Seleccionamos una para datos mixtos
library(cluster)
dist_gower <- daisy(df, metric = "gower")

# Classical MDS
# N rows (objects) x p columns (variables)
# each row identified by a unique row name
fit <- cmdscale(dist_gower,eig=TRUE, k=2) # k is the number of dim
fit # view results

# plot solution
x <- fit$points[,1]
y <- fit$points[,2]
plot(x, y, xlab="Coordinate 1", ylab="Coordinate 2",
     main="Metric MDS", col=datos$output)
legend(x = "topright",         # Posición
       legend = levels(datos$output), # Textos de la leyenda
       col = seq_along(datos$output),          # Colores de las líneas
       lwd = 2)                # Ancho de las líneas


### Con pincode
dist_gower2 <- daisy(df2, metric = "gower")

# Classical MDS
# N rows (objects) x p columns (variables)
# each row identified by a unique row name
fit2 <- cmdscale(dist_gower2,eig=TRUE, k=2) # k is the number of dim
fit2 # view results

# plot solution
x2 <- fit2$points[,1]
y2 <- fit2$points[,2]
plot(x2, y2, xlab="Coordinate 1", ylab="Coordinate 2",
     main="Metric MDS", col=datos$output)
legend(x = "topright",         # Posición
       legend = levels(datos$output), # Textos de la leyenda
       col = seq_along(datos$output),          # Colores de las líneas
       lwd = 2)                # Ancho de las líneas


