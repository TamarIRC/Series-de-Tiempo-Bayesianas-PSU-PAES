### Estimador de Bayes bajo
### funcion de perdida arbitraria
lambda0 = 3.1
n = 50
set.seed(112233)
x = rexp(n, rate=lambda0)

alpha=6
beta=2

# Posterior
posterior_alpha = alpha + n
posterior_beta = beta + sum(x)


### Sol 1 ###
# Loss function
H = function(lambda_hat, posterior_alpha, posterior_beta) {
  aux = integrate(function(lambda) {
    dgamma(lambda, shape=posterior_alpha, rate=posterior_beta) * (lambda-lambda_hat)^4
  }, lower = 0, upper = Inf)$value
  return(aux)
}
# Optimize loss
result = optimize(H, interval = c(0, 10), posterior_alpha = posterior_alpha, posterior_beta = posterior_beta)
result$minimum # 3.287235

### Sol 2 ###
set.seed(1234)
N = 10000
post = rgamma(N, shape=posterior_alpha, rate=posterior_beta)
H = function(lambda_hat, post){
  aux = (post-lambda_hat)^4
  h = mean(aux)
  return(h)
}
result2 = optimize(H, interval = c(0, 10), post=post)
result2$minimum # 3.28653

