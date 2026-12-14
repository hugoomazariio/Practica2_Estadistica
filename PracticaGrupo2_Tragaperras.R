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

#### AMPLIACIÓN: PROBABILIDAD, ESPERANZA Y RETORNO ACUMULADO ####
# Esta parte NO modifica nada de lo anterior: reutiliza los objetos ya creados
# (figuras, probabilidades, ppremios, pnpremio, premiofinal...).

#### PROBABILIDAD DE CADA PREMIO (gráfico) ####
# Gráfico de barras con las probabilidades calculadas antes con dbinom.
# ppremios[1:5, 1] son los 5 premios (la fila 6, "Sin premio", se deja fuera).
b <- barplot(ppremios[1:5, 1] * 100,
             names.arg = c("4 oros", "3 oros", "4 iguales\n(no fresa)",
                           "4 fresas", "3 iguales\n(no fresa)"),
             col = "skyblue", ylab = "Probabilidad (%)", ylim = c(0, 9),
             main = "Probabilidad teórica de cada premio (dbinom)")
# Escribimos el porcentaje encima de cada barra
text(b, ppremios[1:5, 1] * 100, labels = paste0(round(ppremios[1:5, 1] * 100, 2), " %"), pos = 3)

#### ESPERANZA DEL PREMIO ####
# Esperanza: E[X] = suma de (premio * probabilidad de ese premio).
# Es lo que devuelve la máquina de media por cada euro jugado.
esperanza <- sum(premiofinal * ppremios)
esperanza                # 0.7128 -> 71,28 % (cumple el mínimo del 70 %)
1 - esperanza            # Lo que gana la máquina de media por cada euro jugado

# Probabilidad de obtener algún premio en una partida (complementario de "Sin premio")
pgana <- 1 - pnpremio
pgana                    # 0.0934

# En n partidas, el número de partidas con premio sigue una binomial B(n, pgana).
# Probabilidad de ganar algún premio al menos una vez en n = 10 partidas:
1 - dbinom(0, 10, pgana)

#### RETORNO ACUMULADO (SIMULACIÓN) ####
# Simulamos 1.000.000 de partidas y vemos cómo el dinero devuelto por euro jugado
# se acerca al valor teórico (ley de los grandes números).
set.seed(2026)           # Semilla fija para que los resultados sean reproducibles
n <- 1000000
# Cada fila de la matriz es una partida y cada columna una ventana
m <- matrix(sample(figuras, 4 * n, replace = TRUE, prob = probabilidades), ncol = 4)

# Contamos cuántas veces sale cada figura en cada partida
nOroSim <- rowSums(m == "oro")
cnt <- sapply(c("fresa", "naranja", "cereza", "pina"), function(f) rowSums(m == f))

# Categoría de premio de cada partida (1 = premio máximo ... 6 = sin premio).
# Asignamos de menor a mayor premio para que los mejores sobrescriban a los peores.
cat_prem <- rep(6L, n)
cat_prem[cnt[, "naranja"] == 3 | cnt[, "cereza"] == 3 | cnt[, "pina"] == 3] <- 5L
cat_prem[cnt[, "fresa"] == 4] <- 4L
cat_prem[cnt[, "naranja"] == 4 | cnt[, "cereza"] == 4 | cnt[, "pina"] == 4] <- 3L
cat_prem[nOroSim == 3] <- 2L
cat_prem[nOroSim == 4] <- 1L
premios <- premiofinal[cat_prem, 1]     # Euros ganados en cada partida

# Comprobamos que coincide con la función calcularPremio en las primeras 20000 partidas
chk <- sapply(1:20000, function(i) calcularPremio(m[i, ]))
all(chk == premios[1:20000])

# Frecuencia observada frente a probabilidad teórica de cada premio
obs <- table(factor(cat_prem, levels = 1:6, labels = nombresPremios))
data.frame(partidas = as.integer(obs),
           observada = round(as.numeric(obs) / n, 4),
           teorica = round(ppremios[, 1], 4),
           row.names = nombresPremios)

# Retorno total: euros devueltos por cada euro jugado
sum(premios) / n

# Retorno acumulado: dinero devuelto por euro jugado hasta cada partida
idx <- c(seq(100, 10000, by = 100), seq(10500, n, by = 5000))   # Puntos a dibujar
acumulado <- cumsum(premios)[idx] / idx
plot(idx, acumulado, type = "l", log = "x", col = "steelblue", lwd = 2, ylim = c(0.4, 1.1),
     xlab = "Partidas jugadas (escala log)", ylab = "Devuelto por euro jugado",
     main = "Retorno acumulado en 1.000.000 de partidas")
abline(h = 0.7, col = "red", lty = 2, lwd = 2)          # Mínimo legal
abline(h = esperanza, col = "darkgreen", lty = 3, lwd = 2)  # Retorno teórico (esperanza)
legend("topright", c("Retorno acumulado", "Mínimo legal (0,70)", "Teórico (0,7128)"),
       col = c("steelblue", "red", "darkgreen"), lty = c(1, 2, 3), lwd = 2, bty = "n")

#### PARTIDAS CON PREMIO EN 10 JUGADAS (gráfico) ####
# Distribución del nº de partidas con premio en 10 jugadas: B(10, pgana)
k <- 0:10
prob_k <- dbinom(k, 10, pgana)          # P[X = k], k = nº de partidas con premio
b <- barplot(prob_k, names.arg = k, col = c("tomato", rep("steelblue", 10)), border = "white",
             xlab = "Partidas con premio (de 10 jugadas)", ylab = "Probabilidad", ylim = c(0, 0.5),
             main = "Partidas con premio en 10 jugadas: B(10, 0,0934)")
mostrar <- prob_k > 0.005               # Solo etiquetamos las barras visibles
text(b[mostrar], prob_k[mostrar], labels = format(round(prob_k[mostrar], 3), decimal.mark = ","), pos = 3)
legend("topright", c(paste0("Ninguna: ", format(round(prob_k[1], 3), decimal.mark = ",")),
                     paste0("Al menos una: ", format(round(1 - prob_k[1], 3), decimal.mark = ","))),
       fill = c("tomato", "steelblue"), bty = "n")

