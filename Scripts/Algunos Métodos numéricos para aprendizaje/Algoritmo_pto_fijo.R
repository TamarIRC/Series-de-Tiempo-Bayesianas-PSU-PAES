###############################
### Algoritmo de punto fijo ###
###############################
rm(list = ls()); gc()

# Funcion f
f = function(x){
  log(x) / (1+x)
}
plot(curve(f, from=0.2, to=10), type='l', col='blue', xlab='x', ylab='f(x)')

# Libreria para derivar
library(Deriv)

# Derivada de f
df = Deriv(f)
plot(curve(df, from=0.2, to=10), type='l', col='blue', xlab='x', ylab='df(x)/dx')
abline(h=0, col='red')

# Funcion G
G = function(x){
  df(x) + x
}
plot(curve(G, from=0.2, to=10), type='l', col='blue', xlab='x', ylab='G(x)')

# Derivada de G
dG = Deriv(G)
plot(curve(dG, from=0.2, to=10), type='l', col='blue', xlab='x', ylab='dG(x)/dx')

# |dG(x)/dx| para analizar converencia
mod.dG = function(x){
  abs(dG(x))
}
plot(curve(mod.dG, from=0.2, to=10), type='l', col='blue', xlab='x', ylab='|dG(x)/dx|')
abline(h=1, col='red')

# Algoritmo de punto fijo con criterio de parada
x0 = 2
x = c(x0)
x = c(x, G(x[length(x)]))
while(abs(x[length(x)]-x[length(x)-1]) > 0.000001){
  x = c(x, G(x[length(x)]))
}
x[length(x)]

