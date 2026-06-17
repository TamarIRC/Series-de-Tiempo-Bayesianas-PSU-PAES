#########################################
### Metodo de proposito general optim ###
###    para resolver problemas de     ###
###           optimizacion            ###
#########################################
rm(list = ls()); gc()

# Funcion a optimizar
f = function(x){
  x1 = x[1]
  x2 = x[2]
  aux = sin(0.5*x1^2 - 0.25*x2^2 + 3) * cos(2*x1 + 1 - exp(x2))
  return(aux)
}

?optim

# Gradiente de f
grad = function(x){
  x1 = x[1]
  x2 = x[2]
  x1s = x1 * cos(2*x1 - exp(x2) + 1) * cos(0.5*x1^2 - 0.25*x2^2 + 3) - 2*sin(2*x1 - exp(x2) + 1) * sin(0.5*x1^2 - 0.25*x2^2 + 3)
  x2s = exp(x2) * sin(2*x1 - exp(x2) + 1) * sin(0.5*x1^2 - 0.25*x2^2 + 3) - 0.5*x2*cos(2*x1 - exp(x2) + 1) * cos(0.5*x1^2 - 0.25*x2^2 + 3)
  return(c(x1s, x2s))
}

# Algoritmo de optimizacion
prob_opt = optim(par = c(-1,-1), fn = f, gr = grad, method = 'CG')
prob_opt
