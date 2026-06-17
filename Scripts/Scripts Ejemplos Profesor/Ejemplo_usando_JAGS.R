#################################
### Ejemplo de MH usabdo JAGS ###
#################################
rm(list = ls()); gc()

### Modelo estadistico
### xi ~ n(mu, 1), i=1,...,n

### A priori
### mu ~ t-Student con 1 grado de libertad

### Librerias
# install.packages("rjags")
# install.packages("coda")
library(rjags)
library(coda)

### Paso 1: especificar el modelo
mod_string = "model{
  for (i in 1:n) {
    x[i] ~ dnorm(mu, 1/sig2)
  }
  mu ~ dt(0, 1, 1)
  sig2 = 1
}"


### Paso 2: configurar el modelo
x = c(1.2, 1.4, -0.5, 0.3, 0.9, 2.3, 1.0, 0.1, 1.3, 1.9)
n = length(x)
data_jags = list(x = x, n = n)
params = c("mu")
inits = function() {
  inits = list("mu" = 0) # determinista
  # inits = list("mu" = rnorm(1, 0, 1)) # aleatorio
}
mod = jags.model(textConnection(mod_string), data = data_jags, inits = inits, n.chains = 3)

### Paso 3: muestreo a posteriori
update(mod, 500)
mod_sim = coda.samples(model = mod, variable.names = params, n.iter = 1000)
mod_csim = do.call(rbind, mod_sim)

### Paso 4: analisis de convergencia
plot(mod_sim)
# Diagnostico de Gelman
gelman.diag(mod_sim) # si es muy distinto a uno, entonces hay señales de no convergencia para la cadena
# Autocorrelacion
autocorr.diag(mod_sim)
# Tamaño efectivo de la muestra
effectiveSize(mod_sim)
