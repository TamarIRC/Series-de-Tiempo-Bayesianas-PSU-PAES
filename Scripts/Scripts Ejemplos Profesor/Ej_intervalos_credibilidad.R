### Intervalos de credibilidad
rm(list = ls()); gc()

# Datos simulados
n = 50
theta0 = 0.7
set.seed(1234)
x = rbinom(n, size=1, prob=theta0)

# Simulacion distr. a posteriori
N = 1000
alpha0 = 3
beta0 = 2
theta_post = rbeta(N, shape1=sum(x)+alpha0,
                   shape2=length(x)-sum(x)+beta0)

# Explorando distr. a posteriori
plot(density(theta_post))

# Estimador de Bayes
# bajo perdida cuadratica
mean(theta_post)

# Intervalos de credibilidad
alpha = 0.05
# Colas iguales
IC1 = quantile(theta_post, 
               probs=c(alpha/2, 1-alpha/2))
IC1
# Mas alta prob. a posteriori
library(coda)
IC2 = HPDinterval(as.mcmc(theta_post),
                  prob=1-alpha)
IC2
