########################################
### Algoritmo de Newton multivariado ###
########################################
rm(list = ls()); gc()

# Datos
library(boot)
data(urine)
?urine
data = na.omit(urine)
y = data$r
x = scale(data$gravity, center=T, scale=T)

# Funcion de log-verosimilitud
l = function(beta0, beta1){
  N = length(beta0)
  M = length(beta1)
  aux = array(0, c(N,M))
  for(i in 1:N){
    for(j in 1:N){
      aux[i,j] = beta0[i]*sum(y) + beta1[j]*sum(x*y) - sum(log(1+exp(beta0[i] + beta1[j]*x)))
    }
  }
  return(aux)
}

# Grafico de la funcion de log-verosimilitud
library(plotly)
z = l(beta0 = seq(-10, 10, by=0.1), beta1 = seq(-10, 10, by=0.1))
plot_ly(x = seq(-10, 10, by=0.1), y = seq(-10, 10, by=0.1), z = z, type = 'surface') 
plot_ly(x = seq(-10, 10, by=0.1), y = seq(-10, 10, by=0.1), z = z, type = 'contour') 

# Gradiente
grad = function(beta0, beta1){
  aux1 = sum(y) - sum((exp(beta0 + beta1*x)) / (1+exp(beta0 + beta1*x)))
  aux2 = sum(x*y) - sum((x*exp(beta0 + beta1*x)) / (1+exp(beta0 + beta1*x)))
  return(c(aux1, aux2))
}

# Matriz Hessiana
hess = function(beta0, beta1){
  M = array(0, c(2,2))
  M[1,1] = -sum((exp(beta0 + beta1*x)) / (1 + exp(beta0 + beta1*x))^2)
  M[2,2] = -sum((x^2 * exp(beta0 + beta1*x)) / (1 + exp(beta0 + beta1*x))^2)
  M[1,2] = M[2,1] = -sum((x*exp(beta0 + beta1*x)) / (1 + exp(beta0 + beta1*x))^2)
  return(M)
}

# Iteracion de Newton
iter_newton = function(beta0, beta1){
  t(c(beta0, beta1) - t(solve(hess(beta0, beta1))) %*% grad(beta0, beta1))
}

# Funcion de distancia
dist = function(v1,v2){
  sqrt(sum((v1-v2)^2))
}
 
# Algoritmo de Newton (multivariado)
beta0_ini = 0
beta1_ini = 0
theta = c(beta0_ini, beta1_ini)
theta = rbind(theta, iter_newton(beta0_ini, beta1_ini))
while(dist(theta[nrow(theta),], theta[nrow(theta)-1,]) > 0.001){
  theta = rbind(theta, iter_newton(beta0 = theta[nrow(theta),1],
                                   beta1 = theta[nrow(theta),2]))
}

# Resultados del metodo numerico
theta

# Resultados de aplicar el comando glm
lreg = glm(y ~ x, family = binomial)
lreg
