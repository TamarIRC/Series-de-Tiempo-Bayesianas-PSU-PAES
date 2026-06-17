###########################
### Regresion logistica ###
###########################
rm(list=ls()); gc()

### Datos
library('boot')
data('urine')
?urine
str(urine)
head(urine)
dat = na.omit(urine)

### Pre-procesamiento de datos
X = scale(dat[, -1], center = TRUE, scale = TRUE)
head(X)
head(X[, 'gravity'])
colMeans(X)
apply(X, 2, sd)

### A priori de Laplace
ddexp = function(x, mu, tau){
  0.5*tau*exp(-tau*abs(x-mu))
}
curve(ddexp(x, mu = 0.0, tau = 1.0), from = -5.0, to = 5.0, ylab = 'density', main = 'Distribucion de Laplace') 
curve(dnorm(x, mean = 0.0, sd = 1.0), from = -5.0, to = 5.0, lty = 2, add = TRUE) 
legend('topright', legend = c('Laplace', 'Normal'), lty = c(1, 2), bty = 'n')

### Modelo Bayesiano
library('rjags')
mod_spec = 'model{
  for(i in 1:length(y)){
    y[i] ~ dbern(p[i])
    logit(p[i]) = int + b[1]*gravity[i] + b[2]*ph[i] + b[3]*osmo[i] + b[4]*cond[i] + b[5]*urea[i] + b[6]*calc[i]
  }
  int ~ dnorm(0, 1/25)
  for(j in 1:6){
    b[j] ~ ddexp(0, sqrt(2)) # Tiene varianza 1
  }
}'
head(X)
datos_jags = list(y = dat$r, gravity = X[, "gravity"], ph = X[, "ph"], osmo = X[, "osmo"], cond = X[, "cond"], urea = X[, "urea"], calc = X[, "calc"])
parametros = c('int', 'b')
mod = jags.model(textConnection(mod_spec), data = datos_jags, n.chains = 3)
update(mod, 1e3)
mod_sim = coda.samples(model = mod, variable.names = parametros, n.iter = 5e3)
mod_csim = as.mcmc(do.call(rbind, mod_sim))

### Convergencia
plot(mod_sim, ask = TRUE)
gelman.diag(mod_sim)
autocorr.diag(mod_sim)
effectiveSize(mod_sim)

## Resultados
summary(mod_sim)
par(mfrow = c(3, 2))
densplot(mod_csim[, 1:6], xlim = c(-3.0, 3.0))
colnames(X) 
library(coda)
HPDinterval(as.mcmc(mod_csim), prob=0.95)

