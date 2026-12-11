# ============================================================
# ESTADISTICA APLICADA. SEGUNDA PARTE
# TAREA 5. VARIABLES ALEATORIAS CONTINUAS
# Basado exclusivamente en los apuntes del curso (Rincon, 2014)
# ============================================================

library(ggplot2)
library(dplyr)
library(tibble)
library(gridExtra)
set.seed(123)

# ------------------------------------------------------------
# 1. DISTRIBUCION UNIFORME CONTINUA
# ------------------------------------------------------------

# Tiempo de carga U(2,8): histograma, percentil 75 y P(X<4)
n <- 1000
a <- 2; b <- 8
muestra <- runif(n,min=a,max=b)
datos <- data.frame(Muestra=1:n,Tiempo=muestra)
q75_muestral <- quantile(muestra,.75)
q75_teorico <- qunif(.75,min=a,max=b)
prob_menor4 <- punif(4,min=a,max=b)
cat("Percentil 75 muestral=",q75_muestral,
    " Percentil 75 teórico=",q75_teorico,
    " P(X<4)=",prob_menor4,"\n")
ggplot(datos,aes(x=Tiempo)) +
  geom_histogram(aes(y=after_stat(density)),binwidth=.2,boundary=2,
                 fill="lightblue",color="black") +
  stat_function(fun=dunif,args=list(min=2,max=8),color="red",linewidth=1) +
  geom_vline(xintercept=q75_muestral,color="green",linetype="dashed") +
  geom_vline(xintercept=q75_teorico,color="orange",linetype="dashed") +
  labs(title="Tiempo de carga: distribución uniforme U(2,8)",x="Tiempo (segundos)",y="Densidad") +
  theme_minimal()

# Verificación del TCL para uniforme truncada: conservar U(0,1) >= 0.3
# La distribución resultante es uniforme en [0.3,1].
a <- .3; b <- 1
media_poblacional <- (a+b)/2
varianza_poblacional <- (b-a)^2/12
skewness <- function(x) mean((x-mean(x))^3)/(mean((x-mean(x))^2)^(3/2))
kurtosis <- function(x) mean((x-mean(x))^4)/(mean((x-mean(x))^2)^2)
tamanos <- c(5,15,30,60,120)
num_muestras <- 800
resultados <- data.frame()
for (nn in tamanos) {
  medias <- replicate(num_muestras, mean(runif(nn,min=a,max=b)))
  resultados <- rbind(resultados,data.frame(media=medias,n=nn))
}
resultados$n_factor <- factor(paste("n =",resultados$n),levels=paste("n =",tamanos))
print(resultados %>% group_by(n) %>% summarise(media_medias=mean(media),
      varianza_medias=var(media), asimetria=skewness(media), curtosis=kurtosis(media)))
# Curvas normales teóricas para las medias
curvas <- data.frame()
xr <- seq(media_poblacional-4*sqrt(varianza_poblacional/5),
          media_poblacional+4*sqrt(varianza_poblacional/5),length.out=250)
for (nn in tamanos) curvas <- rbind(curvas,data.frame(x=xr,
  densidad=dnorm(xr,mean=media_poblacional,sd=sqrt(varianza_poblacional/nn)),n_factor=paste("n =",nn)))
curvas$n_factor <- factor(curvas$n_factor,levels=levels(resultados$n_factor))
ggplot(resultados,aes(x=media)) +
  geom_histogram(aes(y=after_stat(density)),bins=30,fill="lightblue",color="black") +
  geom_line(data=curvas,aes(x=x,y=densidad),color="red",linewidth=.8) +
  facet_wrap(~n_factor,scales="free_y",ncol=3) +
  labs(title="TCL para la uniforme truncada [0.3,1]",x="Media muestral",y="Densidad") + theme_minimal()

# ------------------------------------------------------------
# 2. DISTRIBUCION EXPONENCIAL
# ------------------------------------------------------------

# Simulaciones con lambda=0.8 y tamaños 10, 50, 100, 500, 1000
lambda <- .8
tamanos <- c(10,50,100,500,1000)
resumen_exp <- data.frame()
for (nn in tamanos) {
  x <- rexp(nn,rate=lambda)
  resumen_exp <- rbind(resumen_exp,data.frame(n=nn,media=mean(x),varianza=var(x),
    mediana=median(x),media_teorica=1/lambda,varianza_teorica=1/lambda^2,
    mediana_teorica=log(2)/lambda))
}
print(resumen_exp)
# Muestra de 1000 observaciones e histograma con densidad teórica
muestra_exp <- rexp(1000,rate=lambda)
ggplot(data.frame(x=muestra_exp),aes(x=x)) +
  geom_histogram(aes(y=after_stat(density)),bins=35,fill="lightblue",color="black") +
  stat_function(fun=dexp,args=list(rate=lambda),color="red",linewidth=1) +
  labs(title="Distribución exponencial: lambda=0.8",x="x",y="Densidad") + theme_minimal()

# ------------------------------------------------------------
# 3. DISTRIBUCION GAMMA
# ------------------------------------------------------------

# TCL: 1000 muestras por tamaño, Gamma(alpha=2.5, lambda=1.8)
alpha <- 2.5; lambda <- 1.8
tamanos <- c(5,10,20,30,50,100)
num_muestras <- 1000
mu <- alpha/lambda
sigma2 <- alpha/lambda^2
res_gamma <- data.frame()
for (nn in tamanos) {
  medias <- replicate(num_muestras,mean(rgamma(nn,shape=alpha,rate=lambda)))
  res_gamma <- rbind(res_gamma,data.frame(media=medias,n=nn,
    varianza_teorica_media=sigma2/nn))
}
print(res_gamma %>% group_by(n) %>% summarise(media_simulada=mean(media),
      varianza_simulada=var(media),media_teorica=mu,
      varianza_teorica=sigma2/first(n)))
res_gamma$n_factor <- factor(paste("n =",res_gamma$n),levels=paste("n =",tamanos))
curvas <- data.frame(); xr <- seq(0,mu+4*sqrt(sigma2/5),length.out=250)
for(nn in tamanos) curvas <- rbind(curvas,data.frame(x=xr,
  y=dnorm(xr,mean=mu,sd=sqrt(sigma2/nn)),n_factor=paste("n =",nn)))
curvas$n_factor <- factor(curvas$n_factor,levels=levels(res_gamma$n_factor))
ggplot(res_gamma,aes(x=media)) +
  geom_histogram(aes(y=after_stat(density)),bins=30,fill="lightblue",color="black") +
  geom_line(data=curvas,aes(x=x,y=y),color="red") + facet_wrap(~n_factor,scales="free_y") +
  labs(title="TCL para medias Gamma(2.5, 1.8)",x="Media muestral",y="Densidad") + theme_minimal()

# Suma de exponenciales: Gamma(n, lambda=1.5)
lambda <- 1.5; N <- 1000
resultados_suma <- data.frame()
for (nn in c(5,10,20)) {
  sumas <- replicate(N,sum(rexp(nn,rate=lambda)))
  resultados_suma <- rbind(resultados_suma,data.frame(valor=sumas,n=nn))
}
resultados_suma$n_factor <- factor(paste("n =",resultados_suma$n))
curvas_suma <- data.frame()
for(nn in c(5,10,20)) {
  xr <- seq(0,max(resultados_suma$valor),length.out=250)
  curvas_suma <- rbind(curvas_suma,data.frame(x=xr,y=dgamma(xr,shape=nn,rate=lambda),
    n_factor=paste("n =",nn)))
}
ggplot(resultados_suma,aes(x=valor)) +
  geom_histogram(aes(y=after_stat(density)),bins=35,fill="lightblue",color="black") +
  geom_line(data=curvas_suma,aes(x=x,y=y),color="red") + facet_wrap(~n_factor,scales="free") +
  labs(title="Suma de exponenciales y distribución Gamma",x="Suma",y="Densidad") + theme_minimal()

# ------------------------------------------------------------
# 4. DISTRIBUCION BETA
# ------------------------------------------------------------

# Convergencia de media y varianza para Beta(2,5), tamaños 100 a 10000
a <- 2; b <- 5
n_total <- 10000
muestra_beta <- rbeta(n_total,shape1=a,shape2=b)
media_teorica <- a/(a+b)
varianza_teorica <- a*b/((a+b)^2*(a+b+1))
tamanos <- seq(100,n_total,by=100)
conv_beta <- data.frame(n=tamanos,
  media=sapply(tamanos,function(nn) mean(muestra_beta[1:nn])),
  varianza=sapply(tamanos,function(nn) var(muestra_beta[1:nn])))
g1 <- ggplot(conv_beta,aes(x=n,y=media)) + geom_line(color="blue") +
  geom_hline(yintercept=media_teorica,color="red",linetype="dashed") +
  labs(title="Convergencia de la media",x="Tamaño de muestra",y="Media muestral") + theme_minimal()
g2 <- ggplot(conv_beta,aes(x=n,y=varianza)) + geom_line(color="blue") +
  geom_hline(yintercept=varianza_teorica,color="red",linetype="dashed") +
  labs(title="Convergencia de la varianza",x="Tamaño de muestra",y="Varianza muestral") + theme_minimal()
grid.arrange(g1,g2,ncol=2)
ggplot(data.frame(x=muestra_beta),aes(x=x)) +
  geom_histogram(aes(y=after_stat(density)),bins=40,fill="lightblue",color="black") +
  stat_function(fun=dbeta,args=list(shape1=a,shape2=b),color="red",linewidth=1) +
  labs(title="Beta(2,5): muestra de tamaño 10000",x="x",y="Densidad") + theme_minimal()

# TCL para Beta(2,5)
tamanos <- c(5,15,30,60,100)
medias_beta <- data.frame()
for(nn in tamanos) medias_beta <- rbind(medias_beta,
  data.frame(media=replicate(1000,mean(rbeta(nn,a,b))),n=nn))
medias_beta$n_factor <- factor(paste("n =",medias_beta$n),levels=paste("n =",tamanos))
curvas <- data.frame(); xr <- seq(0,1,length.out=250)
for(nn in tamanos) curvas <- rbind(curvas,data.frame(x=xr,
  y=dnorm(xr,mean=media_teorica,sd=sqrt(varianza_teorica/nn)),n_factor=paste("n =",nn)))
curvas$n_factor <- factor(curvas$n_factor,levels=levels(medias_beta$n_factor))
ggplot(medias_beta,aes(x=media)) +
  geom_histogram(aes(y=after_stat(density)),bins=30,fill="lightblue",color="black") +
  geom_line(data=curvas,aes(x=x,y=y),color="red") + facet_wrap(~n_factor,scales="free_y") +
  labs(title="TCL para medias Beta(2,5)",x="Media muestral",y="Densidad") + theme_minimal()

# ------------------------------------------------------------
# 5. DISTRIBUCION JI-CUADRADA
# ------------------------------------------------------------

# Convergencia de media y varianza, n=5,20,50 grados de libertad
N <- 10000
grados <- c(5,20,50)
resumen_chi <- data.frame()
for(df in grados) {
  x <- rchisq(N,df=df)
  tamanos <- seq(100,N,by=100)
  resumen_chi <- rbind(resumen_chi,data.frame(df=df,n=tamanos,
    media=sapply(tamanos,function(nn)mean(x[1:nn])),
    varianza=sapply(tamanos,function(nn)var(x[1:nn]))))
}
resumen_chi$df_factor <- factor(paste("gl =",resumen_chi$df))
g1 <- ggplot(resumen_chi,aes(x=n,y=media)) + geom_line() +
  geom_line(aes(y=df),color="red",linetype="dashed") + facet_wrap(~df_factor,scales="free_y") +
  labs(title="Convergencia de la media ji-cuadrada",x="Tamaño de muestra",y="Media") + theme_minimal()
g2 <- ggplot(resumen_chi,aes(x=n,y=varianza)) + geom_line() +
  geom_line(aes(y=2*df),color="red",linetype="dashed") + facet_wrap(~df_factor,scales="free_y") +
  labs(title="Convergencia de la varianza ji-cuadrada",x="Tamaño de muestra",y="Varianza") + theme_minimal()
grid.arrange(g1,g2,ncol=1)
# Histograma para el tamaño mayor y densidad teórica
muestra_chi <- rchisq(10000,df=20)
ggplot(data.frame(x=muestra_chi),aes(x=x)) +
  geom_histogram(aes(y=after_stat(density)),bins=40,fill="lightblue",color="black") +
  stat_function(fun=dchisq,args=list(df=20),color="red") +
  labs(title="Ji-cuadrada con 20 grados de libertad",x="x",y="Densidad") + theme_minimal()

# TCL ji-cuadrada (gl=10)
df <- 10
medias_chi <- replicate(1000,mean(rchisq(30,df=df)))
ggplot(data.frame(media=medias_chi),aes(x=media)) +
  geom_histogram(aes(y=after_stat(density)),bins=30,fill="lightblue",color="black") +
  stat_function(fun=dnorm,args=list(mean=df,sd=sqrt(2*df/30)),color="red") +
  labs(title="TCL para medias ji-cuadrada",x="Media muestral",y="Densidad") + theme_minimal()

# Aditividad: suma de normales estándar al cuadrado
N <- 10000; grados <- c(4,8,12,15)
datos_suma <- data.frame()
for(df in grados) {
  suma <- replicate(N,sum(rnorm(df)^2))
  datos_suma <- rbind(datos_suma,data.frame(valor=suma,gl=paste("gl =",df)))
}
datos_suma$gl <- factor(datos_suma$gl,levels=paste("gl =",grados))
ggplot(datos_suma,aes(x=valor)) +
  geom_histogram(aes(y=after_stat(density)),bins=40,fill="lightblue",color="black") +
  facet_wrap(~gl,scales="free") +
  labs(title="Suma de cuadrados normales estándar",x="Suma",y="Densidad") + theme_minimal()
# Aditividad de dos ji-cuadradas independientes
a <- 4; b <- 7
X <- rchisq(N,df=a); Y <- rchisq(N,df=b); S <- X+Y
cat("Suma ji-cuadrada: media simulada=",mean(S)," varianza=",var(S),
    " media teórica=",a+b," varianza teórica=",2*(a+b),"\n")

# Aproximación normal para gl=10,30,50,100
n_grandes <- c(10,30,50,100)
datos_aprox <- data.frame()
for(df in n_grandes) datos_aprox <- rbind(datos_aprox,
  data.frame(valor=rchisq(10000,df),gl=paste("gl =",df)))
datos_aprox$gl <- factor(datos_aprox$gl,levels=paste("gl =",n_grandes))
curvas_normal <- data.frame()
for(df in n_grandes) {
  xr <- seq(0,max(datos_aprox$valor[datos_aprox$gl==paste("gl =",df)]),length.out=250)
  curvas_normal <- rbind(curvas_normal,data.frame(x=xr,
    densidad=dnorm(xr,mean=df,sd=sqrt(2*df)),gl=paste("gl =",df)))
}
curvas_normal$gl <- factor(curvas_normal$gl,levels=levels(datos_aprox$gl))
ggplot(datos_aprox,aes(x=valor)) +
  geom_histogram(aes(y=after_stat(density)),bins=45,fill="lightblue",color="black") +
  geom_line(data=curvas_normal,aes(x=x,y=densidad),color="red",linewidth=1) +
  facet_wrap(~gl,scales="free") +
  labs(title="Distribución ji-cuadrada y aproximación normal",x="x",y="Densidad",
       caption="Curva roja: densidad normal con media gl y varianza 2gl") + theme_minimal()

# ------------------------------------------------------------
# 6. DISTRIBUCION t DE STUDENT
# ------------------------------------------------------------

# Muestras de tamaño 100, 300 y 1000 de t(5)
set.seed(123)
res_t <- data.frame()
for(nn in c(100,300,1000)) {
  x <- rt(nn,df=5)
  res_t <- rbind(res_t,data.frame(n=nn,media=mean(x),varianza=var(x)))
}
print(res_t)
# Para t(5): media 0 y varianza 5/(5-2)=5/3
muestra_t <- rt(1000,df=5)
ggplot(data.frame(x=muestra_t),aes(x=x)) +
  geom_histogram(aes(y=after_stat(density)),bins=45,fill="lightblue",color="black") +
  stat_function(fun=dt,args=list(df=5),color="red",linewidth=1) +
  stat_function(fun=dnorm,args=list(mean=0,sd=1),color="blue",linewidth=1) +
  labs(title="t(5): densidad teórica y normal estándar",x="x",y="Densidad") + theme_minimal()

# Relación normal-ji-cuadrada: T=X/sqrt(Y/10) ~ t(10)
N <- 1000
X <- rnorm(N); Y <- rchisq(N,df=10)
T <- X/sqrt(Y/10)
ggplot(data.frame(T=T),aes(x=T)) +
  geom_histogram(aes(y=after_stat(density)),bins=35,fill="lightblue",color="black") +
  stat_function(fun=dt,args=list(df=10),color="red") +
  labs(title="Verificación de T ~ t(10)",x="T",y="Densidad") + theme_minimal()

# Estadístico de medias normales: 1000 muestras tamaño 50, T ~ t(49)
T <- replicate(1000,{
  x <- rnorm(50)
  (mean(x)-0)/(sd(x)/sqrt(50))
})
ggplot(data.frame(T=T),aes(x=T)) +
  geom_histogram(aes(y=after_stat(density)),bins=35,fill="lightblue",color="black") +
  stat_function(fun=dt,args=list(df=49),color="red") +
  labs(title="Estadístico de medias: comparación con t(49)",x="T",y="Densidad") + theme_minimal()

# ------------------------------------------------------------
# 7. DISTRIBUCION F DE FISHER
# ------------------------------------------------------------

# a) Si X~t(n), X^2~F(1,n)
N <- 10000; n <- 8
X <- rt(N,df=n); X2 <- X^2
# b) Si X~F(a,b), 1/X~F(b,a)
a <- 5; b <- 10
X <- rf(N,df1=a,df2=b); inversa <- 1/X
# c) Cociente de ji-cuadradas independientes
Xc <- rchisq(N,df=a); Yc <- rchisq(N,df=b)
F_sim <- (Xc/a)/(Yc/b)
# Datos y gráficos comparativos
comparacion_F <- bind_rows(
  data.frame(valor=X2,caso="t(8)^2",teorica="F(1,8)"),
  data.frame(valor=inversa,caso="1/F(5,10)",teorica="F(10,5)"),
  data.frame(valor=F_sim,caso="Cociente ji-cuadradas",teorica="F(5,10)"))
# Histograma separado y densidad teórica de cada propiedad
p1 <- ggplot(data.frame(x=X2),aes(x=x)) +
  geom_histogram(aes(y=after_stat(density)),bins=50,fill="lightblue",color="black") +
  stat_function(fun=df,args=list(df1=1,df2=8),color="red") +
  labs(title="t(8) al cuadrado y F(1,8)",x="x",y="Densidad") + theme_minimal()
p2 <- ggplot(data.frame(x=inversa),aes(x=x)) +
  geom_histogram(aes(y=after_stat(density)),bins=50,fill="lightblue",color="black") +
  stat_function(fun=df,args=list(df1=10,df2=5),color="red") +
  labs(title="Inversa de F(5,10) y F(10,5)",x="x",y="Densidad") + theme_minimal()
p3 <- ggplot(data.frame(x=F_sim),aes(x=x)) +
  geom_histogram(aes(y=after_stat(density)),bins=50,fill="lightblue",color="black") +
  stat_function(fun=df,args=list(df1=5,df2=10),color="red") +
  labs(title="Cociente de ji-cuadradas y F(5,10)",x="x",y="Densidad") + theme_minimal()
grid.arrange(p1,p2,p3,ncol=2)

# ------------------------------------------------------------
# 8. DISTRIBUCION WEIBULL (APARTADO AGREGADO)
# R: dweibull(x, shape, scale); rweibull(n, shape, scale)
# ------------------------------------------------------------

# Densidad y función de distribución
shape <- 2; scale <- 3
x <- seq(0,10,length.out=300)
df_weibull <- data.frame(x=x,densidad=dweibull(x,shape=shape,scale=scale),
                         acumulada=pweibull(x,shape=shape,scale=scale))
g1 <- ggplot(df_weibull,aes(x=x,y=densidad)) + geom_line(color="blue") +
  labs(title="Densidad Weibull",x="x",y="f(x)") + theme_minimal()
g2 <- ggplot(df_weibull,aes(x=x,y=acumulada)) + geom_line(color="red") +
  labs(title="Función de distribución Weibull",x="x",y="F(x)") + theme_minimal()
grid.arrange(g1,g2,ncol=2)

# Gráficas al cambiar el parámetro de forma, manteniendo escala fija
formas <- c(.7,1,1.5,2,3)
datos_forma <- data.frame()
for(sh in formas) datos_forma <- rbind(datos_forma,
  data.frame(x=x,densidad=dweibull(x,shape=sh,scale=3),forma=paste("shape =",sh)))
ggplot(datos_forma,aes(x=x,y=densidad,color=forma)) + geom_line(linewidth=1) +
  labs(title="Weibull: cambio del parámetro de forma",x="x",y="Densidad",color="Parámetro") + theme_minimal()
# Cambio del parámetro de escala, forma fija
escalas <- c(1,2,3,5,7)
datos_escala <- data.frame()
for(sc in escalas) datos_escala <- rbind(datos_escala,
  data.frame(x=x,densidad=dweibull(x,shape=2,scale=sc),escala=paste("scale =",sc)))
ggplot(datos_escala,aes(x=x,y=densidad,color=escala)) + geom_line(linewidth=1) +
  labs(title="Weibull: cambio del parámetro de escala",x="x",y="Densidad",color="Parámetro") + theme_minimal()

# Características teóricas y simuladas
shape <- 2.5; scale <- 4
media_weibull <- scale*gamma(1+1/shape)
varianza_weibull <- scale^2*(gamma(1+2/shape)-gamma(1+1/shape)^2)
moda_weibull <- scale*((shape-1)/shape)^(1/shape)
cv_weibull <- sqrt(varianza_weibull)/media_weibull
cat("Weibull(shape=2.5, scale=4)\nMedia=",media_weibull,
    " Varianza=",varianza_weibull," Moda=",moda_weibull," CV=",cv_weibull,"\n")

# Simulación y comparación con densidad teórica
muestra_weibull <- rweibull(10000,shape=shape,scale=scale)
cat("Media simulada=",mean(muestra_weibull)," Varianza simulada=",var(muestra_weibull),
    "\nMedia teórica=",media_weibull," Varianza teórica=",varianza_weibull,"\n")
ggplot(data.frame(x=muestra_weibull),aes(x=x)) +
  geom_histogram(aes(y=after_stat(density)),bins=40,fill="lightblue",color="black") +
  stat_function(fun=dweibull,args=list(shape=shape,scale=scale),color="red",linewidth=1) +
  labs(title="Simulación Weibull y densidad teórica",x="x",y="Densidad") + theme_minimal()

# Verificación del TCL para medias Weibull
medias_weibull <- replicate(1000,mean(rweibull(50,shape=shape,scale=scale)))
ggplot(data.frame(media=medias_weibull),aes(x=media)) +
  geom_histogram(aes(y=after_stat(density)),bins=30,fill="lightblue",color="black") +
  stat_function(fun=dnorm,args=list(mean=media_weibull,sd=sqrt(varianza_weibull/50)),color="red") +
  labs(title="TCL para medias Weibull",x="Media muestral",y="Densidad") + theme_minimal()

# FIN DE LA TAREA 5
