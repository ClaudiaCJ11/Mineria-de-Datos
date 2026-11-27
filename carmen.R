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



library(dplyr)
library(gtsummary)
datos <- read.csv("datos_mineria.csv")
datos <- datos %>% 
  rename_with(tolower)

#eliminamos la fila X porque es output duplicada
datos <-datos %>% select(-x)

#Cambiamos nombre de los datos
datos <- datos %>% 
  rename(marital_status=marital.status,
         monthly_income=monthly.income,
         education=educational.qualifications,
         family_size=family.size,
         pincode=pin.code,
         customer_type=customer.type)

#cambiamos los datos de caracteres a factores
datos <- datos %>% 
  mutate_if(is.character, as.factor)

## ordenamos algunos factores
datos <- datos %>%
  mutate(
    # Ordenar eje X: de menos a más educado
    education = factor(education, 
                       levels = c("Uneducated", "School", "Graduate", "Post Graduate", "Ph.D")),
    
    # Ordenar eje Y: de menos a más dinero
    monthly_income = factor(monthly_income, 
                            levels = c("No Income", "Below Rs.10000", "10001 to 25000", "25001 to 50000", "More than 50000"))
  )

tbl_summary(datos)

datos <- datos %>%
  mutate(zona_bangalore = case_when(
    # Distrito Comercial, Shivajinagar, MG Road, Shanthi Nagar, etc.
    pincode %in% c("560001", "560002", "560009", "560020", "560025", "560027", "560042", "560046", "560047", "560051", "560052", "560053", "560071") ~ "Centro",
    
    # Jayanagar, JP Nagar, Basavanagudi, Electronic City, Bannerghatta, BTM Layout
    pincode %in% c("560004", "560011", "560028", "560029", "560030", "560041", "560050", "560061", "560062", "560068", "560069", "560070", "560076", "560078", "560085",  "560102", "560036", "560060", "560034", "560109") ~ "Sur",
    
    # Indiranagar, Koramangala, Whitefield, Marathahalli, Bellandur, HAL
    pincode %in% c("560008", "560016", "560017", "560033", "560037", "560038", "560043", "560048", "560066", "560067", "560075", "560087", "560093", "560103", "560049", "560007", "560095") ~ "Este",
    
    # Malleswaram, Hebbal, Yelahanka, Jalahalli, Vidyaranyapura, Yeshwanthpur
    pincode %in% c("560003", "560005", "560012", "560013", "560014", "560015", "560022", "560024", "560032", "560045", "560054", "560064", "560092", "560094", "560097", "560006", "560080", "560055") ~ "Norte",
    
    # Rajajinagar, Vijayanagar, Kengeri, Nayandahalli, Peenya
    pincode %in% c("560010", "560018", "560021", "560023", "560026", "560039", "560040", "560044", "560058", "560072", "560073", "560079", "560086", "560091", "560098", "560104", "560100", "560056", "560096", "560019", "560059") ~ "Oeste",
    
    # Captura cualquier valor residual o mal escrito
    TRUE ~ "Otras Zonas"
  ))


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

library(ggplot2)

# 1. Proyectar la matriz de Gower en 2 dimensiones
mds_coords <- as.data.frame(cmdscale(distancia_gower, k = 2))
colnames(mds_coords) <- c("Dim1", "Dim2")
mds_coords$Cluster <- datos.train$Cluster

# 2. Graficar los 3 clústeres con elipses de confianza
ggplot(mds_coords, aes(x = Dim1, y = Dim2, color = Cluster)) +
  geom_point(size = 2.5, alpha = 0.8) +
  stat_ellipse(level = 0.80, linewidth = 0.8) +
  scale_color_manual(values = c("#00AFBB", "#E7B800", "#FC4E07")) +
  theme_minimal() +
  labs(
    title = "Mapa de Segmentación de Clientes (Proyección MDS)",
    x = "Dimensión 1",
    y = "Dimensión 2",
    color = "Clúster"
  )
#analisis de la grafica
#La proyección bidimensional mediante Escalado Multidimensional (MDS) confirma visualmente la consistencia de la segmentación en tres grupos. A lo largo de la Dimensión 1 (eje horizontal) se produce la separación más marcada: a la derecha (valores positivos) se aísla de forma muy nítida el Clúster 2 (adultos casados, empleados y con altos ingresos), mientras que a la izquierda (valores negativos) se concentran los dos perfiles jóvenes. Por su parte, la Dimensión 2 (eje vertical) logra diferenciar estos dos segmentos juveniles entre sí, situando en la parte inferior al Clúster 1 (hombres estudiantes/empleados con estudios de grado) y en la zona superior al Clúster 3 (mujeres estudiantes de posgrado), observándose un ligero y esperado solapamiento en la frontera entre ambos al compartir edad y estado civil.
library(factoextra)

# Pasar directamente la matriz de disimilitud (Gower) a la función de evaluación
fviz_nbclust(as.matrix(distancia_gower), FUNcluster = pam, method = "silhouette")
#vemos q queremos 3 clusters diferentes porqye hay 3 puntos bien de diferenciados, el de 2 el del 3 y el del 4
## en qué dimensiones lo pinta? PCA??


# Aplicar PAM indicando que queremos 3 clusters
modelo_pam <- pam(distancia_gower, k = 3)



# Añadir los resultados a tus datos
datos.train$Cluster <- as.factor(modelo_pam$clustering)





# 3. Aplicar el clustering jerárquico
# El método "ward.D2" agrupa minimizando la varianza interna de cada grupo, creando árboles muy limpios
modelo_jerarquico <- hclust(distancia_gower, method = "ward.D2") # complete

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


