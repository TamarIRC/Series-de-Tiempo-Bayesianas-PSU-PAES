########################
### Regresion lineal ###
########################
rm(list = ls()); gc()

### Datos
library('car')
data('Leinhardt')
?Leinhardt
head(Leinhardt)
str(Leinhardt)

### Graficos
pairs(Leinhardt)
plot(infant ~ income, data=Leinhardt)
hist(Leinhardt$infant)
hist(Leinhardt$income)

### Transformaciones
Leinhardt$loginfant = log(Leinhardt$infant)
Leinhardt$logincome = log(Leinhardt$income)
plot(loginfant ~ logincome, data=Leinhardt)

### Modelamiento
lmod = lm(loginfant ~ logincome, data=Leinhardt)
summary(lmod)

### Modelo Bayesiano
library('rjags')
mod_spec = 'model{
	for(i in 1:n){
		y[i] ~ dnorm(mu[i], prec)
		mu[i] = b[1] + b[2]*log_income[i]
	}
	for(j in 1:2){
		b[j] ~ dnorm(0, 1/1e6)
	}
	prec ~ dgamma(2.5, 25)
	sig2 = 1 / prec
	sig = sqrt(sig2)
}'
dat = na.omit(Leinhardt)
datos_jags = list(y=dat$loginfant, n=nrow(dat), log_income=dat$logincome)
parametros = c('b', 'sig')
inicializacion = function(){
	init = list('b'=rnorm(2, 0, 100), 'prec'=rgamma(1, 1, 1))
}
mod = jags.model(textConnection(mod_spec), data=datos_jags, inits=inicializacion, n.chains=3)
update(mod, 1000)
mod_sim = coda.samples(model=mod, variable.names=parametros, n.iter=5e3)
mod_csim = do.call(rbind, mod_sim)

### Algunos resultados
library('coda')
HPDlimits = HPDinterval(as.mcmc(mod_csim), prob=0.95)

### Convergencia
plot(mod_sim)
gelman.diag(mod_sim)
autocorr.diag(mod_sim)
effectiveSize(mod_sim)
summary(mod_sim)
summary(lmod)

### Predictiva a posteriori
logincome_new = 6
loginfant_new = rnorm(nrow(mod_csim), mean=mod_csim[,1] + mod_csim[,2]*logincome_new, sd=mod_csim[,'sig'])
loginfant_pred_new = predict(lmod, newdata=data.frame(logincome=logincome_new))
plot(density(loginfant_new))
plot(loginfant ~ logincome, data=Leinhardt)
points(logincome_new, loginfant_pred_new, col="red", type = "p", pch=19)
HPDinterval(as.mcmc(loginfant_new), prob=0.95)

