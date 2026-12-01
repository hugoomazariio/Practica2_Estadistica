# MAQUINA TRAGAPERRAS #
# Instalamos el paquete para que se vea con emoticonos el resultado.
install.packages("remotes")
devtools::install_github("hadley/emo")
library(emo)

# Creacion de objetos.
figuras <- c(emo::ji("strawberry"), "naranja", "cereza", "oro")

# Vector de probabilidades de cada una de las figuras.
probabilidades <- c(0.25, 0.25, 0.25, 0.25)

# Simulacion de una tirada.
sample(x = figuras, size = 1, prob = probabilidades)

# Semilla fija para que los resultados sean reproducibles.
set.seed(2026)

# Simulación de una jugada completa con las tres ventanas.
# Guardamos en el objeto resultado.
ventana1 <- sample(x = figuras, size = 1, prob = probabilidades)
ventana2 <- sample(x = figuras, size = 1, prob = probabilidades)
ventana3 <- sample(x = figuras, size = 1, prob = probabilidades)
resultado <- c(ventana1, ventana2, ventana3)

#### CALCULO DE PROBABILIDADES ####

p3oro <- dbinom(x = 3, size = 3, prob = 0.25) # Probabilidad de los 3 oro.
p3noro <- 3*dbinom(3, 3, 0.25) # Probabilidad de que los 3 no sean oro.
p2oro <- dbinom(2, 3, 0.25) # Probabilidad de que los 2 sean oro.

# Resto de combinaciones que no tienen premio.
p2noro <- 3*dbinom(2, 3, 0.25) # Probabilidad de que 2 no sean oro.
pdist <- 1*0.75*0.5
pnpremio <- p2noro+pdist # Probabilidad de que no haya premio.

# Guardamos las probabilidades de los premios en un vector,
# posteriormente usado.
ppremios <- matrix(c(p3oro, p3noro, p2oro, pnpremio),
                   nrow = 4, ncol = 1, byrow = TRUE)

#### ESTABLECIMIENTO DE PREMIOS ####

# Número de partidas de cada premio.
partpremio <- 1000000*ppremios

# Se debe entregar al menos el 70% en premios.
cantidades <- matrix(c(700000/3, 700000/3, 700000/3,0), 
                     nrow = 4, ncol = 1, byrow = TRUE)

# Dividimos la cantidad total para cada premio entre las partidas con ese premio.
# Así obtenemos el importe por premio.

importe_premio_d <- cantidades/partpremio

# En términos de probabilidades y sobre 1 euro.
matrix(c(0.7/3, 0.7/3, 0.7/3, 0), 
       nrow = 4, ncol = 1, byrow = TRUE)/ppremios

# Redondeamos hacia arriba con la función ceiling
importe_premio_c <- ceiling(importe_premio_d)

# Comprobamos que haya redondeado correctamente.
t(importe_premio_c)%*%partpremio

# Cumple con los requisitos pero vemos si podemos ajustarlo más. 
# Así que, vemos cuánto exceso hay en cada premio.
gastos <- importe_premio_c*partpremio
exceso <- gastos - cantidades
comparativa <- cbind(gastos, cantidades, partpremio, 
                     exceso, importe_premio_c)
colnames(comparativa) <- c("gastos", "cantidades", "partpremio", 
                           "exceso", "importe_premio_c")
rownames(comparativa) <- c("maximo", "segundo", "tercero", "sin premio")
print(comparativa)

# Ajustamos el resultado.
premiofinal <- matrix(c(12, 5, 2, 0), 
                      nrow = 4, ncol = 1, byrow = TRUE)

# Comprobamos de nuevo.
t(premiofinal)%*%partpremio

# Comprobamos el nuevo ajuste de gastos.
nuevosgastos <- premiofinal*partpremio
nuevoexceso <- nuevosgastos - cantidades
ncomparativa <- cbind(nuevosgastos, cantidades, partpremio,
                      nuevoexceso, premiofinal)
colnames(ncomparativa) <- c("ngastos", "cantidades", "partpremio",
                            "nexceso","premiofinal")
rownames(ncomparativa) <- c("maximo", "segundo", "tercero", "sin premio")
print(ncomparativa)

# Asignamos a cada resultado su premio correspondiente.
premio <- 0
if (sum(resultado == "oro") == 3) premio <- premiofinal[1, 1]
if (sum(resultado == "fresa") == 3) premio <- premiofinal[2, 1]
if (sum(resultado == "naranja") == 3) premio <- premiofinal[2, 1]
if (sum(resultado == "cereza") == 3) premio <- premiofinal[2, 1]
if (sum(resultado == "oro") == 2) premio <- premiofinal[3, 1]

#### MOSTRAMOS EL RESULTADO FINAL #### 
cat(" ",resultado,"\n"," Premio:",premio,"euros\n")

