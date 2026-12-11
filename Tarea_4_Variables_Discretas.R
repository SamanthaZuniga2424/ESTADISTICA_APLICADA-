# ============================================================
# ESTADISTICA APLICADA. SEGUNDA PARTE
# TAREA 4. VARIABLES ALEATORIAS DISCRETAS
# Basado exclusivamente en los apuntes del curso (Rincon, 2014)
# ============================================================

library(ggplot2)
library(dplyr)
library(tibble)
library(gridExtra)
set.seed(123)

# ------------------------------------------------------------
# 1. DISTRIBUCION UNIFORME DISCRETA
# ------------------------------------------------------------

# Ejercicio 1: 500 observaciones en {0,1,2,3,4}
x_unif <- 0:4
n_unif <- 500
muestra_unif <- sample(x_unif, n_unif, replace = TRUE)
tabla_unif <- data.frame(Valor = x_unif,
                         Frecuencia_observada = as.numeric(table(factor(muestra_unif, levels=x_unif))),
                         Frecuencia_teorica = rep(n_unif/length(x_unif), length(x_unif)))
print(tabla_unif)
ggplot(tabla_unif, aes(x=factor(Valor))) +
  geom_col(aes(y=Frecuencia_observada), fill="lightblue", color="black", alpha=.7) +
  geom_point(aes(y=Frecuencia_teorica), color="red", size=3) +
  labs(title="Uniforme discreta: frecuencias observadas y teóricas",
       x="Valor", y="Frecuencia", caption="Puntos rojos: frecuencia teórica") +
  theme_minimal()

# Ejercicio 2: TCL, 1000 medias de muestras de tamaño 50
k <- 1000
n <- 50
medias_unif <- replicate(k, mean(sample(1:10, n, replace=TRUE)))
media_teorica <- mean(1:10)
varianza_teorica <- var(1:10) * (9/10) # varianza poblacional con divisor N
# Para la uniforme discreta {1,...,10}: Var(X)=(10^2-1)/12
varianza_teorica <- (10^2-1)/12
cat("Media teórica:", media_teorica, " Varianza de X:", varianza_teorica,
    " Varianza de la media:", varianza_teorica/n, "\n")
ggplot(data.frame(medias=medias_unif), aes(x=medias)) +
  geom_histogram(aes(y=after_stat(density)), bins=30, fill="lightblue", color="black") +
  stat_function(fun=dnorm, args=list(mean=media_teorica, sd=sqrt(varianza_teorica/n)),
                color="red", linewidth=1) +
  labs(title="TCL: medias de la uniforme discreta", x="Media muestral", y="Densidad") +
  theme_minimal()

# ------------------------------------------------------------
# 2. DISTRIBUCIONES BERNOULLI Y BINOMIAL
# ------------------------------------------------------------

# Ejercicio: medicamento con efectividad 0.85 para 20 pacientes
n <- 20; p <- 0.85
x <- 0:n
tabla_bin <- data.frame(x=x, probabilidad=dbinom(x, size=n, prob=p))
print(tabla_bin)
ggplot(tabla_bin, aes(x=x, y=probabilidad)) +
  geom_col(fill="lightblue", color="black") +
  labs(title="Binomial(20, 0.85)", x="Número de pacientes que se curan", y="P(X=x)") +
  theme_minimal()
cat("E(X)=", n*p, " Var(X)=", n*p*(1-p),
    " Desviación estándar=", sqrt(n*p*(1-p)), "\n")

# Simulación de 1000 experimentos
sim_bin <- rbinom(1000, size=20, prob=.85)
cat("Simulación binomial: media=", mean(sim_bin), " varianza=", var(sim_bin),
    "\nValores teóricos: media=", 20*.85, " varianza=", 20*.85*.15, "\n")

# Verificación: suma de dos binomiales independientes
N <- 10000
X <- rbinom(N, size=12, prob=.4)
Y <- rbinom(N, size=8, prob=.4)
S <- X+Y
Z <- rbinom(N, size=20, prob=.4)
cat("Suma de binomiales: media=", mean(S), " varianza=", var(S),
    "\nBinomial directa: media=", mean(Z), " varianza=", var(Z), "\n")
df_comp <- bind_rows(data.frame(valor=S, grupo="Suma: Bin(12,.4)+Bin(8,.4)"),
                     data.frame(valor=Z, grupo="Directa: Bin(20,.4)"))
ggplot(df_comp, aes(x=valor, y=after_stat(density))) +
  geom_histogram(binwidth=1, boundary=-.5, fill="lightblue", color="black") +
  facet_wrap(~grupo) + labs(title="Propiedad aditiva de la binomial", x="Valor", y="Densidad") +
  theme_minimal()

# Aproximación normal para Binomial(100, 0.3)
n <- 100; p <- .3
cat("Condiciones np=", n*p, " y n(1-p)=", n*(1-p), "\n")
x <- 0:n
df_aprox <- data.frame(x=x, binomial=dbinom(x,n,p),
                       normal=pnorm(x+.5, n*p, sqrt(n*p*(1-p))) -
                         pnorm(x-.5, n*p, sqrt(n*p*(1-p))))
ggplot(df_aprox, aes(x=x)) +
  geom_col(aes(y=binomial), fill="lightblue", color="black", alpha=.6) +
  geom_line(aes(y=normal), color="red", linewidth=1) +
  labs(title="Binomial(100, 0.3) y aproximación normal", x="x", y="Probabilidad") +
  theme_minimal()

# TCL: 1000 muestras de tamaño 30 de Binomial(10, 0.7)
k <- 1000; n_muestra <- 30
medias_bin <- replicate(k, mean(rbinom(n_muestra, size=10, prob=.7)))
mu <- 10*.7; sigma2 <- 10*.7*.3
cat("Media teórica=",mu," Varianza de la media=",sigma2/n_muestra,"\n")
ggplot(data.frame(medias=medias_bin), aes(x=medias)) +
  geom_histogram(aes(y=after_stat(density)), bins=30, fill="lightblue", color="black") +
  stat_function(fun=dnorm, args=list(mean=mu, sd=sqrt(sigma2/n_muestra)), color="red") +
  labs(title="TCL para medias binomiales", x="Media muestral", y="Densidad") + theme_minimal()

# ------------------------------------------------------------
# 3. DISTRIBUCION GEOMETRICA
# R usa el número de fracasos antes del primer éxito.
# ------------------------------------------------------------

# Ejercicio: probabilidad de pieza defectuosa p=0.02
p <- .02
x <- 0:250
df_geom <- data.frame(x=x, prob=dbinom(x,1,p))
df_geom$prob <- dgeom(x, prob=p)
df_geom$acumulada <- pgeom(x, prob=p)
g1 <- ggplot(df_geom, aes(x=x, y=prob)) + geom_line(color="blue") +
  labs(title="Función de probabilidad geométrica", x="Fallos antes del primer defecto", y="P(X=x)") + theme_minimal()
g2 <- ggplot(df_geom, aes(x=x, y=acumulada)) + geom_line(color="red") +
  labs(title="Función de distribución geométrica", x="Fallos antes del primer defecto", y="P(X≤x)") + theme_minimal()
grid.arrange(g1,g2,ncol=2)
cat("Media (fallos antes del éxito)=",(1-p)/p,
    " Varianza=",(1-p)/p^2," Desviación estándar=",sqrt(1-p)/p,"\n")

# Simulación de 10,000 ensayos
sim_geom <- rgeom(10000, prob=p)
cat("Media simulada=",mean(sim_geom)," Varianza simulada=",var(sim_geom),"\n")

# Falta de memoria: P(X>s+t | X>s)=P(X>t)
s <- 10; t <- 5
prob_cond <- (1-pgeom(s+t, prob=p))/(1-pgeom(s, prob=p))
prob_directa <- 1-pgeom(t, prob=p)
cat("Falta de memoria: probabilidad condicional=",prob_cond,
    " probabilidad directa=",prob_directa,"\n")

# TCL geométrica: 1000 muestras de tamaño 50
medias_geom <- replicate(1000, mean(rgeom(50, prob=.2)))
mu_geom <- (1-.2)/.2; var_geom <- (1-.2)/(.2^2)
ggplot(data.frame(medias=medias_geom), aes(x=medias)) +
  geom_histogram(aes(y=after_stat(density)), bins=30, fill="lightblue", color="black") +
  stat_function(fun=dnorm, args=list(mean=mu_geom, sd=sqrt(var_geom/50)), color="red") +
  labs(title="TCL para medias geométricas", x="Media muestral", y="Densidad") + theme_minimal()

# ------------------------------------------------------------
# 4. DISTRIBUCION BINOMIAL NEGATIVA
# ------------------------------------------------------------

# Función: compara suma de r geométricas con binomial negativa
comparar_binomial_negativa <- function(r, p, n_sim=10000) {
  suma_geom <- replicate(n_sim, sum(rgeom(r, prob=p)))
  directa <- rnbinom(n_sim, size=r, prob=p)
  datos <- bind_rows(data.frame(valor=suma_geom, metodo="Suma de geométricas"),
                     data.frame(valor=directa, metodo="Binomial negativa directa"))
  print(datos %>% group_by(metodo) %>% summarise(media=mean(valor), varianza=var(valor)))
  ggplot(datos, aes(x=valor, y=after_stat(density))) +
    geom_histogram(binwidth=1, boundary=-.5, fill="lightblue", color="black") +
    facet_wrap(~metodo) + labs(title="Suma de geométricas y binomial negativa", x="Número de fracasos", y="Densidad") +
    theme_minimal()
}
comparar_binomial_negativa(r=4, p=.35, n_sim=10000)

# TCL: 1000 medias de muestras de tamaño 50
r <- 3; p <- .4
medias_bn <- replicate(1000, mean(rnbinom(50, size=r, prob=p)))
mu_bn <- r*(1-p)/p
var_bn <- r*(1-p)/p^2
cat("Binomial negativa: media teórica=",mu_bn," varianza de la media=",var_bn/50,"\n")
ggplot(data.frame(medias=medias_bn), aes(x=medias)) +
  geom_histogram(aes(y=after_stat(density)), bins=30, fill="lightblue", color="black") +
  stat_function(fun=dnorm, args=list(mean=mu_bn, sd=sqrt(var_bn/50)), color="red") +
  labs(title="TCL para medias binomiales negativas", x="Media muestral", y="Densidad") + theme_minimal()

# ------------------------------------------------------------
# 5. DISTRIBUCION DE POISSON
# ------------------------------------------------------------

# TCL para Poisson(lambda=7)
lambda <- 7
medias_pois <- replicate(1000, mean(rpois(50, lambda=lambda)))
ggplot(data.frame(medias=medias_pois), aes(x=medias)) +
  geom_histogram(aes(y=after_stat(density)), bins=30, fill="lightblue", color="black") +
  stat_function(fun=dnorm, args=list(mean=lambda, sd=sqrt(lambda/50)), color="red") +
  labs(title="TCL para Poisson(7)", x="Media muestral", y="Densidad") + theme_minimal()

# Propiedad aditiva Poisson: lambda1+lambda2
N <- 10000
X1 <- rpois(N, lambda=3.5); X2 <- rpois(N, lambda=2.8)
S <- X1+X2; directa <- rpois(N, lambda=6.3)
cat("Suma: media=",mean(S)," varianza=",var(S),
    "\nDirecta: media=",mean(directa)," varianza=",var(directa),"\n")
comparacion <- bind_rows(data.frame(valor=S, metodo="Suma de Poisson"),
                         data.frame(valor=directa, metodo="Poisson(6.3) directa"))
ggplot(comparacion, aes(x=valor, y=after_stat(density))) +
  geom_histogram(binwidth=1, boundary=-.5, fill="lightblue", color="black") +
  facet_wrap(~metodo) + labs(title="Propiedad aditiva de Poisson", x="Valor", y="Densidad") + theme_minimal()

# Extensión: suma de cuatro Poisson independientes
componentes <- replicate(4, rpois(N, lambda=2))
suma4 <- rowSums(componentes)
directa4 <- rpois(N, lambda=8)
cat("Suma de cuatro: media=",mean(suma4)," varianza=",var(suma4),
    "\nPoisson(8): media=",mean(directa4)," varianza=",var(directa4),"\n")

# Inventario: ventas Poisson(8)
lambda <- 8
# a) Con inventario 12, se agota si la demanda es mayor o igual a 13
prob_agotar_12 <- 1-ppois(12, lambda=lambda)
cat("P(agotarse con 12 unidades)=",prob_agotar_12,"\n")
# b) Inventario mínimo para probabilidad de agotarse menor al 5%
inventarios <- 0:40
prob_agotamiento <- 1-ppois(inventarios, lambda=lambda)
inventario_min <- min(inventarios[prob_agotamiento < .05])
cat("Inventario mínimo para riesgo menor a 5%:",inventario_min,
    " con probabilidad=",1-ppois(inventario_min,lambda),"\n")
# c y d) Costo esperado según inventario q:
# unidades no vendidas: 2 c/u; ventas perdidas: 15 c/u; adquisición: 10 c/u
costo_esperado <- function(q, lambda=8) {
  demanda <- 0:100
  prob <- dpois(demanda, lambda)
  sobrantes <- pmax(q-demanda,0)
  faltantes <- pmax(demanda-q,0)
  sum((2*sobrantes + 15*faltantes + 10*q)*prob)
}
costos <- data.frame(inventario=0:30,
                     costo=sapply(0:30, costo_esperado))
print(costos)
q_optimo <- costos$inventario[which.min(costos$costo)]
cat("Inventario óptimo=",q_optimo," costo esperado mínimo=",min(costos$costo),"\n")
ggplot(costos, aes(x=inventario,y=costo)) + geom_line(color="blue") +
  geom_point(aes(x=q_optimo,y=min(costos$costo)), color="red", size=3) +
  labs(title="Costo esperado según nivel de inventario", x="Unidades al inicio del día", y="Costo esperado") + theme_minimal()

# ------------------------------------------------------------
# 6. DISTRIBUCION HIPERGEOMETRICA (APARTADO AGREGADO)
# X = número de éxitos al extraer n elementos sin reemplazo
# N: población; M: éxitos en la población; n: tamaño de muestra
# ------------------------------------------------------------

N <- 20; M <- 7; n <- 5
x <- max(0,n-(N-M)):min(n,M)
df_hip <- data.frame(x=x, prob=dhyper(x, m=M, n=N-M, k=n))
print(df_hip)
cat("Media teórica=",n*M/N,
    " Varianza teórica=",n*(M/N)*(1-M/N)*((N-n)/(N-1)),"\n")
ggplot(df_hip,aes(x=x,y=prob)) + geom_col(fill="lightblue",color="black") +
  labs(title="Distribución hipergeométrica",x="Número de éxitos",y="P(X=x)") + theme_minimal()

# Gráficas al cambiar parámetros
parametros <- list(c(20,7,5), c(20,10,5), c(30,10,5), c(30,10,10))
datos_hip <- data.frame()
for (par in parametros) {
  NN <- par[1]; MM <- par[2]; nn <- par[3]
  xx <- max(0,nn-(NN-MM)):min(nn,MM)
  datos_hip <- rbind(datos_hip,data.frame(x=xx,prob=dhyper(xx,MM,NN-MM,nn),
      parametros=paste0("N=",NN,", M=",MM,", n=",nn)))
}
ggplot(datos_hip,aes(x=x,y=prob)) + geom_col(fill="lightblue",color="black") +
  facet_wrap(~parametros,scales="free_x") +
  labs(title="Distribución hipergeométrica: cambio de parámetros",x="Número de éxitos",y="Probabilidad") + theme_minimal()

# Simulación y verificación del TCL
N <- 30; M <- 12; n <- 10
mu_hip <- n*M/N
var_hip <- n*(M/N)*(1-M/N)*((N-n)/(N-1))
medias_hip <- replicate(1000, mean(rhyper(30, m=M, n=N-M, k=n)))
cat("Hipergeométrica: media de X=",mu_hip," varianza de X=",var_hip,
    "\nMedia de medias simuladas=",mean(medias_hip),"\n")
ggplot(data.frame(medias=medias_hip),aes(x=medias)) +
  geom_histogram(aes(y=after_stat(density)),bins=30,fill="lightblue",color="black") +
  stat_function(fun=dnorm,args=list(mean=mu_hip,sd=sqrt(var_hip/30)),color="red") +
  labs(title="TCL: medias muestrales hipergeométricas",x="Media muestral",y="Densidad") + theme_minimal()

# FIN DE LA TAREA 4
