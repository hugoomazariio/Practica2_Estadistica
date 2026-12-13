# MAQUINA TRAGAPERRAS  - Grupo 2#
# Instalamos el paquete para que el resultado se vea con emoticonos -- SOLO SE DEBE INSTALAR UNA VEZ.
install.packages("remotes")
remotes::install_github("hadley/emo")
library(emo)

#### CREACIÓN DE OBJETOS ####
#Trabajamos con etiquetas de texto para hacer los cálculos y comparaciones.
figuras <- c("fresa", "naranja", "cereza", "pina", "oro")

# Vector de probabilidades de cada una de las figuras.
probabilidades <- c(0.3, 0.2, 0.2, 0.2, 0.1)

#Emoji de cada figura.
emojis <- c(
      fresa = emo::ji("strawberry"),
      naranja = emo::ji("orange"),
      cereza = emo::ji("cherries"),
      pina = emo::ji("pineapple"),
      oro = emo::ji("gem_stone"))


#### SIMULACIONES INICIALES ####
# Simulación de una jugada
sample(x = figuras, size = 1, prob = probabilidades)

# Semilla fija para que los resultados sean reproducibles.
set.seed(2026)

# Simulación de una jugada completa con las cuatro ventanas.
ventana1 <- sample(x = figuras, size = 1, prob = probabilidades)
ventana2 <- sample(x = figuras, size = 1, prob = probabilidades)
ventana3 <- sample(x = figuras, size = 1, prob = probabilidades)
ventana4 <- sample(x = figuras, size = 1, prob = probabilidades)
resultado <- c(ventana1, ventana2, ventana3, ventana4)
resultado


#### CALCULO DE PROBABILIDADES ####
# Cada ventana es un experimento de Bernoulli independiente, por lo que el número de veces
# que sale una figura en las cuatro ventanas sigue una binomial (n = 4, p)
# Primer premio: 4 oros
p4oro <- dbinom(x = 4, size = 4, prob = 0.1)

#Segundo premio: 3 oros
p3oro <- dbinom(3, 4, 0.1)

# Tercer premio: 4 frutas iguales (que no sean fresas)
p4FrutasIgual <- 3*dbinom(4, 4, 0.2) # Multiplicamos por 3 porque hay 3 frutas a parte de la fresa

# Cuarto premio: 4 fresas
p4fresas <-dbinom(4, 4, 0.3)

# Quinto premio: 3 frutas iguales (que no sean fresas) (reembolso)
p3FrutasIgual<- 3*dbinom(3, 4, 0.2)

# Sin premio: El resto de combinaciones (suceso complementario)
pnpremio <- 1 - (p4oro + p3oro + p4FrutasIgual + p4fresas + p3FrutasIgual)

# Guardamos las probabilidades de los premios en un vector para usarlo después

ppremios <- matrix(c(p4oro, p3oro, p4FrutasIgual, p4fresas, p3FrutasIgual, pnpremio),
                   nrow = 6, ncol = 1, byrow = TRUE)
nombresPremios <- c("4 oros", "3 oros", "4 iguales (no fresa)", 
                    "4 fresas", "3 iguales (no fresa)", "Sin premio")
rownames(ppremios) <- nombresPremios
sum(ppremios) # Las probabilidades suman 1
ppremios


#### ESTABLECIMIENTO DE PREMIOS ####
# Número de partidas de cada premio.
partpremio <- 1000000*ppremios

# Se debe entregar al menos el 70% en premios.
# Inicilamente repartimos la misma cantidad entre los 5 premios
cantidades <- matrix(c(700000/5, 700000/5, 700000/5, 700000/5, 700000/5, 0), 
                     nrow = 6, ncol = 1, byrow = TRUE)

# Dividimos la cantidad total para cada premio entre las partidas con ese premio.
# Así obtenemos el importe por premio.
importe_premio_d <- cantidades/partpremio

# En términos de probabilidades y sobre 1 euro
matrix(c(0.7/5, 0.7/5, 0.7/5, 0.7/5, 0.7/5, 0), 
       nrow = 6, ncol = 1, byrow = TRUE)/ppremios

# Los premios son múltiplos de 1 euro: redondeamos hacia arriba con la función ceiling
importe_premio_c <- ceiling(importe_premio_d)

# Comprobamos que haya redondeado correctamente (cumple el 70%).
t(importe_premio_c)%*%partpremio

# Cumple con los requisitos pero vemos si podemos ajustarlo más. 
# Así que, vemos cuánto exceso hay en cada premio.
gastos <- importe_premio_c*partpremio
exceso <- gastos - cantidades
comparativa <- cbind(gastos, cantidades, partpremio, 
                     exceso, importe_premio_c)
colnames(comparativa) <- c("gastos", "cantidades", "partpremio", 
                           "exceso", "importe_premio_c")
rownames(comparativa) <- nombresPremios
print(comparativa)

# Ajustamos el resultado.
premiofinal <- matrix(c(1500, 50, 30, 20, 1, 0), 
                      nrow = 6, ncol = 1, byrow = TRUE)

# Comprobamos de nuevo (mayor de 700000).
t(premiofinal)%*%partpremio

# Comprobamos el nuevo ajuste de gastos.
nuevosgastos <- premiofinal*partpremio
nuevoexceso <- nuevosgastos - cantidades
ncomparativa <- cbind(nuevosgastos, cantidades, partpremio,
                      nuevoexceso, premiofinal)
colnames(ncomparativa) <- c("ngastos", "cantidades", "partpremio",
                            "nexceso","premiofinal")
rownames(ncomparativa) <- nombresPremios  
print(ncomparativa)

#### ASIGNACIÓN DE PREMIOS ####
# Asignamos a cada resultado su premio correspondiente.
calcularPremio <- function(resultado) {
  nOro <- sum(resultado == "oro")
  nFresa <- sum(resultado == "fresa")
  nNaranja <- sum(resultado == "naranja")
  nCereza <- sum(resultado == "cereza")
  nPina <- sum(resultado == "pina")
  
  if(nOro == 4) {
    premiofinal[1, 1]
  } else if(nOro == 3) {
    premiofinal[2, 1]
  } else if (nNaranja == 4 || nCereza == 4 || nPina == 4) {
    premiofinal[3, 1]
  } else if (nFresa == 4) {
    premiofinal[4, 1]
  } else if (nNaranja == 3 || nCereza == 3 || nPina == 3) {
    premiofinal[5, 1]
  } else {
    0
  }
}

premio <- calcularPremio(resultado)
cat(" ", emojis[resultado], "\n", " Premio:", premio, "euros\n")

# COMPROBACIÓN DEL CÁLCULO DE PREMIOS
calcularPremio(c("oro", "oro", "oro", "oro"))          # 1500
calcularPremio(c("oro", "oro", "oro", "fresa"))        # 50
calcularPremio(c("pina", "pina", "pina", "pina"))      # 30
calcularPremio(c("fresa", "fresa", "fresa", "fresa"))  # 20
calcularPremio(c("cereza", "cereza", "cereza", "oro")) # 1
calcularPremio(c("pina", "pina", "fresa", "fresa"))    # 0

#### SIMULACIÓN DE UNA PARTIDA COMPLETA ####
# Juega una partida completa y muestra el resultado.
jugar <- function() {
  resultado <- sample(x = figuras, size = 4, replace = TRUE, prob = probabilidades)
  premio <- calcularPremio(resultado)
  cat(" ", emojis[resultado], "\n", " Premio:", premio, "euros\n")
  invisible(premio)
}

jugar()