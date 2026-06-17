###Raiz Unitaria

#Random Walks
require(tseries)
set.seed(6713)
par(mfrow=c(3,1))
x = e = rnorm(1000)
for (t in 2:1000) x[t] = x[t-1] + e[t]
plot(x, type="l",main="Caminata Aleatoria")
acf(x,main="Caminata Aleatoria",lag.max=30)
adf.test(x,k=1)

y=diff(x)
plot(x, type="l",main="Caminata Aleatoria")
plot(y, type="l",main="Caminata Aleatoria Diferenciada")
acf(y,lag.max=30)

x=arima.sim(n=1000,model=list(ar=c(0.9)))
acf(x,main="Decaimiento Exponencial",lag.max=30)

###Linear Trend

par(mfrow=c(2,1))
t<-1:1000
t<-cumsum(runif(1000))
x = e = rnorm(1000)
for (i in 1:1000) x[i] = t[i] + e[i]
plot(x, type="l",main="Tendencia Lineal")
acf(x,lag.max=30)
adf.test(x,k=1)
require(fUnitRoots)
adfTest(x, lags = 1, type = c("nc")) #esta versión nos sirve
plot(diff(x), type="l",main="Tendencia Lineal Diferenciada")
acf(diff(x))
pacf(diff(x))
adf.test(diff(x))
adfTest(diff(x), lags = 1, type = c("nc"))
acf(diff(x))
pacf(diff(x))
modelo=arima(x,order=c(1,1,1),include.mean=T)
coeftest(modelo)
tsdiag(modelo)

modelo2=auto.arima(x)
tsdiag(modelo2)

###Quadratic Trend

par(mfrow=c(2,1))
t<-1:1000
x = e = rnorm(1000)
for (i in 1:1000) x[i] = t[i] + t[i]**2 + e[i]
#x=x-mean(x)
plot(x, type="l",main="Tendencia Cuadratica")
acf(x)
adfTest(x, lags = 1, type = c("c"))
plot(diff(x), type="l",main="Tendencia Cuadratica Diferenciada")
acf(diff(x))
adfTest(diff(x), lags = 1, type = c("c"))
plot(diff(diff(x)), type="l",main="Tendencia Cuadratica Diferenciada")
acf(diff(diff(x)))
pacf(diff(diff(x)))
adfTest(diff(diff(x)), lags = 1, type = c("c"))

modelo=arima(x,order=c(0,2,2),include.mean=TRUE)
tsdiag(modelo)


#Simulación ARIMA
x = arima.sim(model = list(order=c(1,1,0),ar=0.8),n=1000)

###Ajustando un ARIMA

set.seed(1)
x = arima.sim(model = list(order=c(1,1,0),ar=c(0.8)),n=1000)
x
n= length(x)
n
par(mfrow=c(2,1))
acf(x,lag.max=30)
ts.plot(x)
adfTest(x, lags = 1, type = c("c"))
adfTest(diff(x), lags = 1, type = c("c"))
fit   = arima(x, order=c(1,1,0))
fit
tsdiag(fit,gof.lag=20)


phi  = fit$coef[1]
sigma2 = fit$sigma

pi=c()
pi[1] = -(1+phi)
pi[2] = phi

X.hat = c()

## PredicciÛn a h-pasos :

h = 24
 
X.hat[1] = -pi[1]*x[n]-pi[2]*x[n-1]
X.hat[2] = -pi[1]*X.hat[1]-pi[2]*x[n]

for( j in 3:h){
X.hat[j] = -pi[1]*X.hat[j-1]-pi[2]*X.hat[j-2]
}

X.hat

library(forecast)
h=24
fore = predict(fit, n.ahead=h)
Pred = fore$pred
Sd   = fore$se
Sd
plot(1:n,x, type="l", xlim=c(0,1025), ylim=c(-150,70), xlab="", bty="n", las=1, lwd=3)
title( "Prediccion a 24 pasos ARIMA(1,1,0)", cex.main =2)
lines(Pred, type="l", col="darkred" , lwd=3 )
lines(Pred+1.96*Sd, lty="dashed", col="darkblue", lwd=3)
lines(Pred-1.96*Sd, lty="dashed", col="darkblue",lwd=3)

ts.plot(austres)  
adfTest(austres, lags = 1, type = c("nc")) #esta versión nos sirve
adfTest(diff(austres), lags = 1, type = c("nc")) #esta versión nos sirve
par(mfrow=c(2,1))
acf(diff(austres))
pacf(diff(austres))
fit   = arima(austres, order=c(1,1,1))
fit
tsdiag(fit,gof.lag=20)
modelo2=auto.arima(austres)

library(forecast)
h=24
fore = predict(fit, n.ahead=h)
Pred = fore$pred
Sd   = fore$se
Sd
plot(1:length(austres),austres, type="l", xlim=c(0,120), ylim=c(13000,20000), xlab="", bty="n", las=1, lwd=3)
title( "Prediccion a 24 pasos ARIMA(1,1,1)", cex.main =2)
lines((length(austres)+1):(length(austres)+24),Pred, type="l", col="darkred" , lwd=3 )
lines((length(austres)+1):(length(austres)+24),Pred+1.96*Sd, lty="dashed", col="darkblue", lwd=3)
lines((length(austres)+1):(length(austres)+24),Pred-1.96*Sd, lty="dashed", col="darkblue",lwd=3)