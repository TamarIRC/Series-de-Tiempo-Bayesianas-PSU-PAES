########################################
### Algoritmo de Metropolis-Hastings ###
########################################
rm(list=ls()); gc()

### Modelo estadistico
### xi ~ n(mu, 1), i=1,...,n

### A priori
### mu ~ t-Student con 1 grado de libertad

### Librerias
# install.packages("coda")
library(coda)

### Funcion auxiliar para computar la prob de acept-rech
lg = function(mu, n, xbar){
  mu2 = mu^2
  n * (xbar*mu - mu2/2) - log(1+mu2)
}

### Algoritmo Metropolis-Hastings
mh = function(n, xbar, n.iter, mu0, sig0){
  mu.post = numeric(n.iter)
  acept = 0
  mu.aux = mu0
  lg.aux = lg(mu = mu.aux, n = n, xbar = xbar)  
  for (i in 1:n.iter){
    mu.cand = rnorm(1, mean = mu.aux, sd = sig0)
    lg.cand = lg(mu = mu.cand, n = n, xbar = xbar)
    lalpha = lg.cand - lg.aux
    alpha = exp(lalpha)   
    u = runif(1)
    if(u < alpha){
      mu.aux = mu.cand
      acept = acept + 1
      lg.aux = lg.cand
    }
    mu.post[i] = mu.aux
  }
  list(mu = mu.post, acept = acept/n.iter)
}

### Datos
x = c(1.2, 1.4, -0.5, 0.3, 0.9, 2.3, 1.0, 0.1, 1.3, 1.9)

### Medidas descriptivas
xbar = mean(x)
n = length(x)

### Muestreo a posteriori: caso 1
post = mh(n = n, xbar = xbar, n.iter = 1e3, mu0 = 0, sig0 = 3)
str(post)
traceplot(as.mcmc(post$mu))

### Muestreo a posteriori: caso 2
post = mh(n = n, xbar = xbar, n.iter = 1e3, mu0 = 0, sig0 = 0.05)
str(post)
traceplot(as.mcmc(post$mu))

### Muestreo a posteriori: caso 3
post = mh(n = n, xbar = xbar, n.iter = 1e4, mu0 = 0, sig0 = 0.9)
str(post)
traceplot(as.mcmc(post$mu))

### Muestreo a posteriori: caso 4
post = mh(n = n, xbar = xbar, n.iter = 1e3, mu0 = 30, sig0 = 0.9)
str(post)
traceplot(as.mcmc(post$mu))

### Combinando varias cadenas
post1 = mh(n = n, xbar = xbar, n.iter = 1e3, mu0 = 30.0, sig0 = 0.9)
post2 = mh(n = n, xbar = xbar, n.iter = 1e3, mu0 = 10.0, sig0 = 1.2)
post3 = mh(n = n, xbar = xbar, n.iter = 1e3, mu0 = 0.0, sig0 = 0.9)
post4 = mh(n = n, xbar = xbar, n.iter = 1e3, mu0 = -10.0, sig0 = 1.2)
post5 = mh(n = n, xbar = xbar, n.iter = 1e3, mu0 = -30.0, sig0 = 0.9)
pmc = mcmc.list(as.mcmc(post1$mu), as.mcmc(post2$mu), as.mcmc(post3$mu), as.mcmc(post4$mu), as.mcmc(post5$mu))
traceplot(pmc)

### Estimador de Bayes bajo perdida cuadratica
### Caso 3
post = mh(n = n, xbar = xbar, n.iter = 1e3, mu0 = 0, sig0 = 0.9)
mu.post = as.mcmc(post$mu)
mean(mu.post) # Est de Bayes

### Intervalos de credibilidad
alpha = 0.05
# De colas iguales
IC1 = quantile(mu.post, probs = c(alpha/2, 1-alpha/2))
IC1
# De más alta densidad
IC2 = HPDinterval(mu.post, prob = 1-alpha)
IC2

### Intervalo predictivo a posteriori
N = 1000
x_pred = rnorm(N, mean=mu.post, 1) # predictiva a posteriori
x_pred = as.mcmc(x_pred)
# Colas iguales
IP1 = quantile(x_pred, probs = c(alpha/2, 1-alpha/2))
IP1
# Mas alta densidad
IP2 = HPDinterval(x_pred, prob=1-alpha)
IP2
