### Ejemplo de intervalos predictivos a posteriori

# Datos simulados
n = 50
theta0 = 0.5
set.seed(123)
x = rnorm(n, mean=theta0, sd=1)

# Muestra a posteriori
N = 100
media_post = sum(x)/(n+1)
var_post = 1/(n+1)
theta_post = rnorm(N, mean=media_post, sd=sqrt(var_post))

# Estimacion de Bayes (bajo perdida cuadratica)
theta_bayes = mean(theta_post)

# Intervalo de credibilidad
alpha = 0.05
# Colas iguales
IC1 = quantile(theta_post, probs=c(alpha/2, 1-alpha/2))
# Mas alta probabilidad
library(coda)
IC2 = HPDinterval(as.mcmc(theta_post), prob=1-alpha)

# Muestra predictiva a posteriori
x_pred = rnorm(N, mean=theta_post, 1)

# Intervalo predictivo a posteriori
# Colas iguales
IP1 = quantile(x_pred, probs=c(alpha/2, 1-alpha/2))
# Mas alta probabilidad
IP2 = HPDinterval(as.mcmc(x_pred), prob=1-alpha)
