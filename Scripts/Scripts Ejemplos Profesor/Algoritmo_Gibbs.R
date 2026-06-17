##########################
### Algoritmo de Gibbs ###
##########################

### Modelo Estadistico
### xi ~ N(mu, sig^2), i=1,...,n

### A priori
### mu ~ N(mu0, sig0^2)
### sig^2 ~ IG(alpha0, beta0)

### Librerias
# install.packages("coda")
library(coda)

### Funcion para actualizar mu
update_mu = function(n, xbar, sig2, mu_0, sig2_0){
  sig2_1 = 1 / (n/sig2 + 1/sig2_0)
  mu_1 = sig2_1*(n*xbar/sig2 + mu_0/sig2_0)
  rnorm(n = 1, mean = mu_1, sd = sqrt(sig2_1))
}

### Funcion para actualizar sig^2
update_sig2 = function(n, x, mu, alpha_0, beta_0){
  alpha_1 = alpha_0 + n/2
  sumsq = sum((x - mu)^2)
  beta_1 = beta_0 + sumsq/2
  out_gamma = rgamma(n = 1, shape = alpha_1, rate = beta_1)
  1/out_gamma
}

### Algoritmo de Gibbs
gibbs = function(x, n_iter, init, prior){
	xbar = mean(x)
	n = length(x)
	mu_out = numeric(n_iter)
	sig2_out = numeric(n_iter)
	mu_now = init$mu
	for(i in 1:n_iter){
		sig2_now = update_sig2(n = n, x = x, mu = mu_now, alpha_0 = prior$alpha_0, beta_0 = prior$beta_0)
		mu_now = update_mu(n = n, xbar = xbar, sig2 = sig2_now, mu_0 = prior$mu_0, sig2_0 = prior$sig2_0)
		sig2_out[i] = sig2_now
		mu_out[i] = mu_now 
	}
	cbind(mu = mu_out, sig2 = sig2_out)
}

### Datos
x = c(1.2, 1.4, -0.5, 0.3, 0.9, 2.3, 1.0, 0.1, 1.3, 1.9)

### Medidas descriptivas
xbar = mean(x)
n = length(x)

### Hiperparametros de la distribucion a priori
prior = list()
prior$mu_0 = 0
prior$sig2_0 = 0.1
prior$alpha_0 = 1
prior$beta_0 = 1

### Inicializacion de la cadena
init = list()
init$mu = 0

### Muestreo a posteriori
post = gibbs(x = x, n_iter = 1e3, init = init, prior = prior)

### Algunos resultados
plot(as.mcmc(post))
summary(as.mcmc(post))
