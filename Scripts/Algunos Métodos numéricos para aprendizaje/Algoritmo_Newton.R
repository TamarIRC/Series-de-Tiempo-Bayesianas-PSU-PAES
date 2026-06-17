###########################
### Algoritmo de Newton ###
###########################

# Grafico de la funcion ln(x)/(1+x)
curve(log(x)/(1+x), from=2, to=6)

h = function(x){
  ((1+x)*(1+(1/x)-log(x))) / (3+(4/x)+(1/x^2)-2*log(x))
}
actualizacion = function(x){
  x + h(x)
}
met_newton = function(x0, niter){
  x = rep(0, niter+1)
  x[1] = x0
  for(i in 1:niter){
    x[i+1] = actualizacion(x[i])
  }
  return(x)
}

met_newton(x0 = 3, niter = 10)
met_newton(x0 = 3, niter = 20)

result = met_newton(x0 = 3, niter = 100)
plot(ts(result))
