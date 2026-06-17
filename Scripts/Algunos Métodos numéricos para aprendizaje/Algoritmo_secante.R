###############################
### Algoritmo de la secante ###
###############################
rm(list = ls()); gc()

# Datos
x = c(1.77, -0.23, 2.76, 3.80, 3.47, 56.75, -1.34, 4.24, -2.44, 3.29, 3.71, -2.40, 4.53, -0.07, -1.05, -13.87, -2.53, -1.75, 0.27, 43.21)

# Funcion de log-verosimilitud
l = function(theta){
  n = length(theta)
  aux = rep(0, n)
  for(i in 1:n){
    aux[i] = -n*log(pi) - sum(log(1+(x-theta[i])^2))
  }
  return(aux)
}

# Grafico de la funcion de log-verosimilitud
theta = seq(-50, 50, by=0.01)
plot(theta, l(theta), type='l')
library(plotly)
plot_ly(x=theta, y=l(theta), mode='lines')

# Actualizacion
deriv_logver = function(x, theta){
  aux1 = x-theta
  aux2 = 1 + aux1^2
  aux3 = sum((2*aux1)/aux2)
  return(aux3)
}
actualizacion = function(x, theta_n, theta_n_1){
  aux1 = deriv_logver(x, theta_n) * ((theta_n - theta_n_1) / (deriv_logver(x, theta_n) - deriv_logver(x, theta_n_1)))
  aux2 = theta_n - aux1
  return(aux2)
}

# Metodo de la secante
metodo_secante = function(x, theta0, theta1, niter){
  theta = rep(0, niter+2)
  theta[1] = theta0
  theta[2] = theta1
  for(i in 1:niter){
    theta[i+2] = actualizacion(x=x, theta_n = theta[i+1], theta_n_1 = theta[i])
  }
  return(theta)
}

# Ejecucion del metodo de la secante
theta0 = -2
theta1 = -1
theta_n = metodo_secante(x=x, theta0 = theta0, theta1 = theta1, niter=50)
plot(theta_n, type='l', col='blue')
theta_n
