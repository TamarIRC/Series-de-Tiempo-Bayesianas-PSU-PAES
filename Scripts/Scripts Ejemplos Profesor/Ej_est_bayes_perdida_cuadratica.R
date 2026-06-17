### Ejemplo de estimador de Bayes
### bajo funcion de perdida
### cuadratica
rm(list = ls()); gc()

# Datos simulados
n = 50
p0 = 0.7
set.seed(1234)
x = rbinom(n, size=1, prob=p0)

# EMV
mean(x)

# Distribucion a posteriori
c(sum(x)+1, n-sum(x)+1) # Beta(41,11)
curve(dbeta(x, shape1=41, shape2=11),
      from=0, to=1, col='blue')

# Estimador de Bayes bajo perdida cuadratica
# via simulacion
mean(rbeta(1000, shape1=41, shape2=11))

# Idea para determinar un intervalo de 
# confianza bayesiano
IC = c(qbeta(0.025, shape1=41, shape2=11),
       qbeta(0.975, shape1=41, shape2=11))
IC
