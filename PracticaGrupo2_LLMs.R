# MAQUINA TRAGAPERRAS #
# Instalamos el paquete para que se vea con emoticonos el resultado.
install.packages("remotes")
devtools::install_github("hadley/emo")
library(emo)

# Creacion de objetos.
fresa <- emo::ji("strawberry")
naranja <- emo::ji("orange")
cereza <- emo::ji("cherries")
pina <- emo::ji("pineapple")
oro <- emo::ji("gem_stone")

figuras <- c(fresa, naranja, cereza, pina, oro)

# Vector de probabilidades de cada una de las figuras.
probabilidades <- c(0.3, 0.2, 0.2, 0.2, 0.1)

# Simulacion de una tirada.
# sample(x = figuras, size = 1, prob = probabilidades)

# Semilla fija para que los resultados sean reproducibles.
set.seed(2026)

# Simulación de una jugada completa con las tres ventanas.
# Guardamos en el objeto resultado.
ventana1 <- sample(x = figuras, size = 1, prob = probabilidades)
ventana2 <- sample(x = figuras, size = 1, prob = probabilidades)
ventana3 <- sample(x = figuras, size = 1, prob = probabilidades)
ventana4 <- sample(x = figuras, size = 1, prob = probabilidades)
resultado <- c(ventana1, ventana2, ventana3, ventana4)

#### CALCULO DE PROBABILIDADES ####

p4oro <- dbinom(x = 4, size = 4, prob = 0.1) # Probabilidad de los 4 oro.
p3oro <- dbinom(3, 4, 0.1) # Probabilidad de que los 3 sean oro. # Segundo Premio
p4FrutasIgual <- 3*dbinom(4, 4, 0.2) # Tercer premio Frutas iguales que no sean Fresas.
p4fresas <-dbinom(4, 4, 0.3) # Cuarto premio
p3FrutasIgual<- 3*dbinom(3, 4, 0.2) # Nos da el reembolso (Quinto premio)

# Resto de combinaciones que no tienen premio.
p4noro <- 4*dbinom(4, 4, 0.9) # Probabilidad de que los 4 no sean oro.
p3noro <- 4*dbinom(3, 4, 0.9) # Probabilidad de que 3 no sean oro.
p4NoFresas<- 1 - p4fresas
p4FrutasDistintas <- 1- p4FrutasIgual
p3FrutasDistintas <- 1- p3FrutasIgual

pdist <- 1*0.6*0.3*0.1
pnpremio <- 1 - (p4oro + p3oro + p4FrutasIgual + p4fresas + p3FrutasIgual)

# Guardamos las probabilidades de los premios en un vector,
# posteriormente usado.
ppremios <- matrix(c(p4oro, p3oro, p4FrutasIgual, p4fresas, p3FrutasIgual, pnpremio),
                   nrow = 6, ncol = 1, byrow = TRUE)

sum(ppremios)

#### ESTABLECIMIENTO DE PREMIOS ####
# Premios: 3 oros x
# 3 Fresas: 1 euro
# 2 Oros 


# Número de partidas de cada premio.
partpremio <- 1000000*ppremios

# Se debe entregar al menos el 70% en premios.
cantidades <- matrix(c(700000/5, 700000/5, 700000/5, 700000/5, 700000/5, 0), 
                     nrow = 6, ncol = 1, byrow = TRUE)

# Dividimos la cantidad total para cada premio entre las partidas con ese premio.
# Así obtenemos el importe por premio.

importe_premio_d <- cantidades/partpremio

# En términos de probabilidades y sobre 1 euro.
matrix(c(0.7/5, 0.7/5, 0.7/5, 0.7/5, 0.7/5, 0), 
       nrow = 6, ncol = 1, byrow = TRUE)/ppremios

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
premiofinal <- matrix(c(1500, 50, 30, 20, 1, 0), 
                      nrow = 6, ncol = 1, byrow = TRUE)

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

