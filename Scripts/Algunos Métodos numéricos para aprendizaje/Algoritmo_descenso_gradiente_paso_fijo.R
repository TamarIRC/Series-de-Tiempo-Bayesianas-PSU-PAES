###########################################
### Algoritmo de descenso del gradiente ###
###          con paso fijo              ###
###########################################
rm(list = ls()); gc()

# Funcion a analizar
f = function(x1, x2){
  return(sin(0.5*x1^2-0.25*x2^2+3)*cos(2*x1+1-exp(x2)))
}

# Grafico de la funcion
x1 = seq(-2, 2, by = 0.1)
x2= seq(-2, 2, by = 0.1)
z = outer(x1, x2, FUN = 'f')
persp(x1, x2, z)
contour(x1, x2, z)
image(x1, x2, z)
contour(x1, x2, z, add = T)
library(plotly)
plot_ly(x = x1, y = x2, z = z, type = 'surface')
plot_ly(x = x1, y = x2, z = z, type = 'contour')

# Gradiente de f
grad = function(x1, x2){
  x1s = x1*cos(2*x1 - exp(x2) + 1)*cos(0.5*x1^2 - 0.25*x2^2 + 3) - 2*sin(2*x1 - exp(x2) + 1) * sin(0.5*x1^2 - 0.25*x2^2 + 3)
  x2s = exp(x2) * sin(2*x1 - exp(x2) + 1) * sin(0.5*x1^2 - 0.25*x2^2 + 3) - 0.5*x2*cos(2*x1 - exp(x2) + 1) * cos(0.5*x1^2 - 0.25*x2^2 + 3)
  return(c(x1s, x2s))
}

# Actualizacion del gradiente
actualizacion_grad = function(x1, x2, h){
  aux = grad(x1, x2)
  x1s = aux[1] * h
  x2s = aux[2] * h
  return(c(x1s, x2s))
}

# Punto inicial
x1.0 = -1
x2.0 = -1

# Grafico de contorno mas punto inicial
image(x1, x2, z, main = paste('x1=',x1.0,'; x2=',x2.0, sep = ''))
contour(x1, x2, z, add = T)
points(x1.0, x2.0, col = 'blue', pch = 19)

# Iteraciones con h = 0.1
hn = actualizacion_grad(x1 = x1.0, x2 = x2.0, h = 0.1)
x1.0 = x1.0 - hn[1]
x2.0 = x2.0 - hn[2]
image(x1, x2, z, main = paste('x1=',x1.0,'; x2=',x2.0, sep = ''))
contour(x1, x2, z, add = T)
points(x1.0, x2.0, col = 'blue', pch = 19)

# Iteraciones con h = 1
hn = actualizacion_grad(x1 = x1.0, x2 = x2.0, h = 1)
x1.0 = x1.0 - hn[1]
x2.0 = x2.0 - hn[2]
image(x1, x2, z, main = paste('x1=',x1.0,'; x2=',x2.0, sep = ''))
contour(x1, x2, z, add = T)
points(x1.0, x2.0, col = 'blue', pch = 19)
