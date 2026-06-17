#########################
### ANOVA a un factor ###
#########################
rm(list=ls()); gc()

### Datos
data("PlantGrowth")
?PlantGrowth
head(PlantGrowth)
str(PlantGrowth)

### Graficos
boxplot(weight ~ group, data = PlantGrowth)

### Modelamiento
lmod = lm(weight ~ group, data = PlantGrowth)
summary(lmod)
mean(PlantGrowth$weight[PlantGrowth$group=="ctrl"])
mean(PlantGrowth$weight[PlantGrowth$group=="trt1"])
mean(PlantGrowth$weight[PlantGrowth$group=="trt2"])
anova(lmod)
plot(lmod)

### Modelo Bayesiano
library('rjags')
mod_spec = 'model{
  for(i in 1:length(y)){
    y[i] ~ dnorm(mu[grp[i]], prec[grp[i]])
  }
  for(j in 1:3){
    mu[j] ~ dnorm(0, 1/1e6)
  }
  prec ~ dgamma(2.5, 2.5)
  sig = sqrt(1/prec)
}'
str(PlantGrowth)
datos_jags = list(y = PlantGrowth$weight, grp = as.numeric(PlantGrowth$group))
parametros = c('mu', 'sig')
inicializacion = function(){
  ini = list('mu' = rnorm(3, 0, 100), 'prec' = rgamma(1, 1, 1))}
mod = jags.model(textConnection(mod_spec), data = datos_jags, inits = inicializacion, n.chains = 3)
update(mod, 1e3)
mod_sim = coda.samples(model = mod, variable.names = parametros, n.iter = 5e3)
mod_csim = as.mcmc(do.call(rbind, mod_sim))

### Convergencia
plot(mod_sim)
gelman.diag(mod_sim)
autocorr.diag(mod_sim)
effectiveSize(mod_sim)

### Residuos
pm_params = colMeans(mod_csim)
coefficients(lmod)
yhat = pm_params[1:3][datos_jags$grp]
resid = datos_jags$y - yhat
plot(resid)
plot(yhat, resid)

### Resultados
summary(mod_sim)
HPDinterval(mod_csim)

### Probabilidad que el tratamiento 1 aumente el rendimiento medio
mean(mod_csim[,3] > mod_csim[,1])
