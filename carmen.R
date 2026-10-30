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

library(cluster)
library(dplyr)
set.seed(123)
n=dim(datos)[1]
indices=seq(1:n)
indices.train=sample(indices,size=n*.6,replace=FALSE)
indices.test=sample(indices[-indices.train],size=n*.2,replace=FALSE)
indices.valid=indices[-c(indices.train,indices.test)]
datos.train=datos[indices.train,]
datos.test=datos[indices.test,]
datos.valid=datos[indices.valid,]
summary(datos.train)

datos_clustering <- datos.train %>%
  # 1. Excluir target y variables geográficas puras
  select(-output,-feedback, -latitude, -longitude, -pincode) %>% 
  # 2. Asegurar que las variables de texto sean tratadas como categorías
  mutate(across(where(is.character), as.factor))

#matriz distancias gower
distancia_gower <- daisy(datos_clustering, metric = "gower")
library(factoextra)

# Pasar directamente la matriz de disimilitud (Gower) a la función de evaluación
fviz_nbclust(as.matrix(distancia_gower), FUNcluster = pam, method = "silhouette")
#vemos q queremos 3 clusters diferentes porqye hay 3 puntos bien de diferenciados, el de 2 el del 3 y el del 4


# Aplicar PAM indicando que queremos 3 clusters
modelo_pam <- pam(distancia_gower, k = 3)



# Añadir los resultados a tus datos
datos.train$Cluster <- as.factor(modelo_pam$clustering)





# 3. Aplicar el clustering jerárquico
# El método "ward.D2" agrupa minimizando la varianza interna de cada grupo, creando árboles muy limpios
modelo_jerarquico <- hclust(distancia_gower, method = "ward.D2")

#Analizamos las distancias entre los elementos de los diferentes 3 cluster que hemos hecho, vemos que cuadra guay


# 4. Visualizar el dendograma
fviz_dend(modelo_jerarquico,
          k = 3,                 # Corta el árbol en 3 grupos (el número óptimo que descubriste)
          cex = 0.5,             # Reduce el tamaño del texto para que no se superpongan las hojas
          color_labels_by_k = TRUE, # Colorea las ramas según el grupo
          rect = TRUE,           # Dibuja rectángulos alrededor de los clústeres
          main = "Dendograma de Segmentación de Clientes")

#Ahora vamos a ver los datos con nuestros cluster para ver si les podemos poner nombre

datos.train %>%
  # 1. Excluir variables que no aportan al perfil (coordenadas y código postal)
  select(-latitude, -longitude, -pincode) %>% 
  
  # 2. Generar la tabla cruzada por los 3 clústeres
  tbl_summary(
    by = Cluster, # Divide la tabla en 3 columnas (una por cada clúster)
    
    # 3. Personalizar qué métricas mostrar
    statistic = list(
      all_continuous() ~ "{mean} ({sd})", # Para la edad: muestra la Media y la Desviación Estándar
      all_categorical() ~ "{n} ({p}%)"    # Para el resto: muestra Cantidad y Porcentaje
    ),
    
    # 4. Redondear la edad a 1 decimal para que sea más legible
    digits = all_continuous() ~ 1
  ) %>%
  # SOLUCIÓN: Forzar la simulación del p-valor para evitar el error FEXACT
  add_p(test.args = all_categorical() ~ list(simulate.p.value = TRUE)) %>% 
  
  bold_labels()
#Habria que analizar la tabla esa para ver cuales son nuestros grupos y como los nombramos


