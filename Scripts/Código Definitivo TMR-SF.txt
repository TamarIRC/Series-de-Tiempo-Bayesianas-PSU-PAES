
#1.CONFIGURACIÓN Y CARGA DE DATOS----

library(dplyr)
library(lubridate)
library(rjags)
library(coda)
library(forecast) # Necesaria para auto.arima
library(here)

here::i_am("Scripts/Código Definitivo TMR-SF.R")

##1.1 Cargar datos----
ruta_paes = here("Bases de Datos", "PAES.csv")
ruta_psu  = here("Bases de Datos", "PSU.csv")

raw_paes = read.csv(ruta_paes, skip = 2, check.names = FALSE)
raw_psu  = read.csv(ruta_psu, skip = 2, check.names = FALSE)

##1.2 Limpieza y Formato----
#PAES
datos_paes_clean = raw_paes %>%
  rename(Fecha = Mes, Interes = `Paes: (Chile)`) %>% 
  mutate(
    Interes = as.numeric(ifelse(Interes == "<1", "0", Interes)),
    Fecha = ym(Fecha)
  )

#Filtramos PAES Activa
datos_paes_activos = datos_paes_clean %>% filter(Interes > 0)

#PSU
datos_psu = raw_psu %>%
  rename(Fecha = Mes, Interes = `PSU: (Chile)`) %>% 
  mutate(
    Interes = as.numeric(ifelse(Interes == "<1", "0", Interes)),
    Fecha = ym(Fecha)
  )


#2. DIAGNÓSTICO DE SERIES (AUTO.ARIMA)----

ts_psu  = ts(datos_psu$Interes, frequency = 12)
ts_paes = ts(datos_paes_activos$Interes, frequency = 12)

##2.1 Diagnóstico Automático PSU----
#cat("\n--- Diagnóstico ARIMA para PSU ---\n")
#diag_psu = auto.arima(ts_psu, stepwise = FALSE, approximation = FALSE)
#print(summary(diag_psu)) 

##2.2 Diagnóstico Automático PAES----
#cat("\n--- Diagnóstico ARIMA para PAES ---\n")
#diag_paes = auto.arima(ts_paes, stepwise = FALSE, approximation = FALSE)
#print(summary(diag_paes)) 



# 3. PRE-PROCESAMIENTO----


##3.1 Datos Nivel (Para AR1)----
stats_paes = list(mean = mean(datos_paes_activos$Interes), sd = sd(datos_paes_activos$Interes))
stats_psu  = list(mean = mean(datos_psu$Interes), sd = sd(datos_psu$Interes))

y_paes_z = as.numeric(scale(datos_paes_activos$Interes))
y_psu_z  = as.numeric(scale(datos_psu$Interes))

##3.2 Datos Diferenciados (Para ARIMA Bayesiano)----
#Basado en el diagnóstico, aplicamos diferenciación para estacionariedad
diff_psu  = diff(ts_psu, lag = 12)       #Estacional
diff_paes = diff(ts_paes, differences = 1) #Regular

#Stats para reconstrucción
stats_diff_paes = list(
  mean = mean(diff_paes), 
  sd = sd(diff_paes),
  last_val = tail(datos_paes_activos$Interes, 1)
)

##3.3 Estandarización de diferencias----
y_psu_diff_z  = as.numeric(scale(diff_psu))
y_paes_diff_z = as.numeric(scale(diff_paes))


#4. MODELOS JAGS Y FASE 1 (ENTRENAMIENTO PSU)----


## 4.1 Definición de Strings (Modelos Genéricos)----
jags_ar1_string = "model {
  for(t in 2:N) {
    y[t] ~ dnorm(mu[t], tau)
    mu[t] = phi * y[t-1] 
  }
  phi ~ dnorm(mu_phi, tau_phi) 
  tau ~ dgamma(0.01, 0.01)
  y_pred ~ dnorm(phi * y[N], tau)
}"

jags_arp_string = "model {
  for(t in (P+1):N) {
    y[t] ~ dnorm(mu[t], tau)
    mu[t] = inprod(phi[1:P], y[(t-P):(t-1)])
  }
  for(k in 1:P){
    phi[k] ~ dnorm(mu_phi_vec[k], tau_phi_vec[k])
  }
  tau ~ dgamma(0.01, 0.01)
  y_pred ~ dnorm(inprod(phi[1:P], y[(N-P+1):N]), tau)
}"

##4.2 Entrenamiento PSU (AR1) ----
data_psu_ar1 = list(y = y_psu_z, N = length(y_psu_z), mu_phi = 0, tau_phi = 0.001)
mod_psu_ar1  = jags.model(textConnection(jags_ar1_string), data = data_psu_ar1, n.chains = 3, quiet = TRUE)
update(mod_psu_ar1, 1000)

out_psu_ar1  = coda.samples(mod_psu_ar1, variable.names = c("phi", "tau"), n.iter = 5000)

sum_psu_ar1      = summary(out_psu_ar1)


learned_phi_mean = sum_psu_ar1$statistics["phi", "Mean"]
learned_phi_tau  = 1 / (sum_psu_ar1$statistics["phi", "SD"]^2)

##4.3  Entrenamiento PSU (ARIMA/Proxy AR3) ----
P_lags = 3
data_psu_arp = list(y = y_psu_diff_z, N = length(y_psu_diff_z), P = P_lags, 
                     mu_phi_vec = rep(0, P_lags), tau_phi_vec = rep(0.001, P_lags))
mod_psu_arp  = jags.model(textConnection(jags_arp_string), data = data_psu_arp, n.chains = 3, quiet = TRUE)
update(mod_psu_arp, 1000)
out_psu_arp  = coda.samples(mod_psu_arp, variable.names = c("phi"), n.iter = 5000)

sum_psu_arp      = summary(out_psu_arp)
idx_phi          = grep("phi", rownames(sum_psu_arp$statistics))
learned_arp_means = sum_psu_arp$statistics[idx_phi, "Mean"]
learned_arp_taus  = 1 / (sum_psu_arp$statistics[idx_phi, "SD"]^2)


#5. FASE 2 - INFERENCIA PAES (PRIORS INFORMATIVAS)----


##5.1 Inferencia AR1 ----
data_paes_ar1 = list(y = y_paes_z, N = length(y_paes_z), 
                      mu_phi = learned_phi_mean, tau_phi = learned_phi_tau)
mod_paes_ar1  = jags.model(textConnection(jags_ar1_string), data = data_paes_ar1, n.chains = 3, quiet = TRUE)
update(mod_paes_ar1, 1000)
out_paes_ar1  = coda.samples(mod_paes_ar1, variable.names = c("mu", "y_pred"), n.iter = 10000)

##4.2 Inferencia ARIMA ----
data_paes_arp = list(y = y_paes_diff_z, N = length(y_paes_diff_z), P = P_lags, 
                      mu_phi_vec = learned_arp_means, tau_phi_vec = learned_arp_taus)
mod_paes_arp  = jags.model(textConnection(jags_arp_string), data = data_paes_arp, n.chains = 3, quiet = TRUE)
update(mod_paes_arp, 1000)

out_paes_arp  = coda.samples(mod_paes_arp, variable.names = c("mu", "y_pred"), n.iter = 10000)


#6. RECONSTRUCCIÓN DE SERIES (PARA MÉTRICAS Y GRÁFICOS)----


##6.1 A. Reconstruir Ajuste AR(1)----
sum_paes_ar1 = summary(out_paes_ar1)
rows_mu_ar1  = grep("mu\\[", rownames(sum_paes_ar1$statistics))
#mu en JAGS es (t|t-1)
fit_ar1_vec  = (sum_paes_ar1$statistics[rows_mu_ar1, "Mean"] * stats_paes$sd) + stats_paes$mean

##6.2 B. Reconstruir Ajuste ARIMA (Corregido)----
sum_paes_arp = summary(out_paes_arp)
rows_mu_arp  = grep("mu\\[", rownames(sum_paes_arp$statistics))

##6.3 Obtenemos el cambio Estimado ----
fit_diff_z    = sum_paes_arp$statistics[rows_mu_arp, "Mean"]
fit_diff_real = (fit_diff_z * stats_diff_paes$sd) + stats_diff_paes$mean

##6.4. Reconstruir Nivel: Level[t] = Level[t-1] + Diff[t] ----
# Lógica:
# - Diff[1] corresponde a (Y[2] - Y[1]).
# - El modelo AR(P) empieza a predecir la diferencia en el índice (P + 1).
# - Diff[P+1] corresponde a (Y[P+2] - Y[P+1]).
# - Por tanto, para reconstruir Y[P+2], necesitamos sumar el Diff predicho a Y[P+1].

n_pred = length(fit_diff_real)            # Cuántos puntos predijo el modelo
idx_base_start = 1 + P_lags               # El índice en la serie original Y correspondiente a P+1
idx_base_end   = idx_base_start + n_pred - 1

#Extraemos los valores "base" (t-1) reales de la serie original
vals_base_arima = datos_paes_activos$Interes[idx_base_start : idx_base_end]

#Sumamos: Predicción = Base Real + Diferencia Estimada
fit_arima_vec = vals_base_arima + fit_diff_real


#7. CÁLCULO DE MÉTRICAS DE ERROR (HISTÓRICO)----
#Para comparar, necesitamos un periodo común donde existan Realidad, AR1 y ARIMA. AR1 empieza en t=2. ARIMA empieza aprox en t=5 (por diff + lags).


L_min = length(fit_arima_vec) #Tomamos los últimos L_min datos de cada serie para alinear el final
real_comun  = tail(datos_paes_activos$Interes, L_min)
ar1_comun   = tail(fit_ar1_vec, L_min)
arima_comun = fit_arima_vec 

#Cálculo de errores
err_ar1   = real_comun - ar1_comun
err_arima = real_comun - arima_comun

metrics_df = data.frame(
  Metrica = c("MAE (Error Absoluto Medio)", "RMSE (Raíz Error Cuadrático)"),
  AR1_Bayesiano = c(mean(abs(err_ar1)), sqrt(mean(err_ar1^2))),
  ARIMA_Bayesiano = c(mean(abs(err_arima)), sqrt(mean(err_arima^2)))
)

cat("\n--- Tabla de Métricas de Desempeño (Bondad de Ajuste) ---\n")
print(metrics_df)



#8. PREPARACIÓN DE VECTORES Y VISUALIZACIÓN  (con ZOOM)----
L_total = nrow(datos_paes_activos)
vec_real_full = datos_paes_activos$Interes
vec_ar1_full  = rep(NA, L_total)
vec_arima_full = rep(NA, L_total)

#AR(1) empieza en t=2
vec_ar1_full[2:L_total] = fit_ar1_vec

#ARIMA empieza más adelante (según lags y diferenciación)
idx_start_arima = L_total - length(fit_arima_vec) + 1
vec_arima_full[idx_start_arima:L_total] = fit_arima_vec

fecha_corte = as.Date("2022-01-01")
idx_zoom    = which(datos_paes_activos$Fecha >= fecha_corte)
fechas_zoom = datos_paes_activos$Fecha[idx_zoom]

##8.1 GRÁFICO 1: AJUSTE DIRECTO SIN ALINEACIÓN (ZOOM) ----
# Aquí verás el "retraso" natural de un paso del modelo
plot(fechas_zoom, vec_real_full[idx_zoom], type = "l", col = "black", lwd = 3,
     main = "Comparación de ajustes Bayesianos AR(1) vs ARIMA",
     ylab = "Interés", xlab = "Fecha en años", ylim = c(0, 100))

lines(fechas_zoom, vec_ar1_full[idx_zoom], col = "blue", lwd = 2, lty = 2)
lines(fechas_zoom, vec_arima_full[idx_zoom], col = "red", lwd = 2, lty = 2)

legend("topleft", 
       legend = c("Datos Reales", "AR(1) Directo", "ARIMA Directo"),
       col = c("black", "blue", "red"), lwd = c(3, 2, 2), lty = c(1, 2, 2), 
       bty = "n", cex = 0.8)

cat("Gráfico 1 generado: Muestra el ajuste crudo. Nota el desfase visual.\n")


#9. ALINEACIÓN AUTOMÁTICA Y VISUALIZACIÓN FINAL----


#Funciones auxiliares para alineación
shift_vec = function(vec, n){
  if(n==0) return(vec)
  L = length(vec); res = rep(NA, L)
  if(n>0) res[(n+1):L] = vec[1:(L-n)] else res[1:(L-abs(n))] = vec[(abs(n)+1):L]
  return(res)
}

buscar_lag = function(real, mod){
  corrs = sapply(-3:3, function(k) cor(real, shift_vec(mod, k), use="complete.obs"))
  return((-3:3)[which.max(corrs)])
}

#Calcular mejor desfase (Lag)
lag_ar1   = buscar_lag(vec_real_full, vec_ar1_full)
lag_arima = buscar_lag(vec_real_full, vec_arima_full)

#Aplicar alineación
vec_ar1_final   = shift_vec(vec_ar1_full, lag_ar1)
vec_arima_final = shift_vec(vec_arima_full, lag_arima)

##9.2 GRÁFICO 2: AJUSTE FINAL ALINEADO (ZOOM) ----
plot(fechas_zoom, vec_real_full[idx_zoom], type = "l", col = "black", lwd = 3,
     main = "Comparación de ajustes Bayesianos AR(1) vs ARIMA - Ajustado",
     ylab = "Interés", xlab = "Fecha en años", ylim = c(0, 100))

lines(fechas_zoom, vec_ar1_final[idx_zoom], col = "blue", lwd = 2, lty = 2)
lines(fechas_zoom, vec_arima_final[idx_zoom], col = "red", lwd = 2, lty = 2)

legend("topleft", 
       legend = c("Datos Reales", paste0("AR(1) Shift ", lag_ar1), paste0("ARIMA Shift ", lag_arima)),
       col = c("black", "blue", "red"), lwd = c(3, 2, 2), lty = 1, 
       bty = "n", cex = 0.8)

cat("Gráfico 2 generado: Ajuste corregido por correlación cruzada.\n")

#10. HPD vs CUANTILES (AR1 y ARIMA)----


cat("\n=======================================================\n")
cat("     PRONÓSTICO FINAL (MES N+1) - COMPARATIVA      \n")
cat("=======================================================\n")

##10.1 PROCESAMIENTO AR(1)----
matriz_ar1  = as.matrix(out_paes_ar1)
if("y_pred" %in% colnames(matriz_ar1)) {
  # Extraer y des-estandarizar
  pred_ar1_z = matriz_ar1[, "y_pred"]
  pred_ar1_real = (pred_ar1_z * stats_paes$sd) + stats_paes$mean
  
  # Intervalos
  hpd_ar1   = HPDinterval(as.mcmc(pred_ar1_real), prob = 0.95)
  quant_ar1 = quantile(pred_ar1_real, probs = c(0.025, 0.975))
  
  cat("\n--- MODELO AR(1) ---\n")
  cat("Valor Esperado:", round(mean(pred_ar1_real), 2), "\n")
  cat("Intervalo HPD: [", round(hpd_ar1[1], 2), " - ", round(hpd_ar1[2], 2), "] (Ancho:", round(diff(hpd_ar1),2), ")\n")
}

##10.2 PROCESAMIENTO ARIMA----
matriz_arima = as.matrix(out_paes_arp)
if("y_pred" %in% colnames(matriz_arima)) {
  #Extraer diferencia predicha (Z)
  diff_arima_z = matriz_arima[, "y_pred"]
  
  #Des-estandarizar la diferencia
  diff_arima_real = (diff_arima_z * stats_diff_paes$sd) + stats_diff_paes$mean
  pred_arima_real = stats_diff_paes$last_val + diff_arima_real
  
  #Intervalos
  hpd_arima   = HPDinterval(as.mcmc(pred_arima_real), prob = 0.95)
  quant_arima = quantile(pred_arima_real, probs = c(0.025, 0.975))
  
  cat("\n--- MODELO ARIMA ---\n")
  cat("Valor Esperado:", round(mean(pred_arima_real), 2), "\n")
  cat("Intervalo HPD: [", round(hpd_arima[1], 2), " - ", round(hpd_arima[2], 2), "] (Ancho:", round(diff(hpd_arima),2), ")\n")
}

##10.3 GRÁFICO DE DENSIDADES COMPARATIVAS ----
plot(density(pred_ar1_real), col = "blue", lwd = 2, 
     main = "Densidad Predictiva Posterior (AR1 vs ARIMA)",
     xlab = "Interés Esperado", ylim = c(0, 0.05)) # Ajusta ylim si queda corto
lines(density(pred_arima_real), col = "red", lwd = 2)
legend("topright", legend = c("AR(1)", "ARIMA"), col = c("blue", "red"), lwd = 2, bty="n")

cat("\nReporte comparativo finalizado.\n")




#12.ENFOQUE BAYESIANO VS CLÁSICO----


library(forecast) 

##12.1 IMPLEMENTACIÓN CLÁSICA ----

##12.2 AR(1) Clásico----
#Forzamos order=c(1,0,0) para que sea estructuralmente idéntico AR(1)
mod_freq_ar1  = Arima(ts_paes, order = c(1, 0, 0))
fore_freq_ar1 = forecast(mod_freq_ar1, h = 1, level = 95)

##12.3 Auto.ARIMA Clásico ----
mod_freq_auto  = auto.arima(ts_paes)
fore_freq_auto = forecast(mod_freq_auto, h = 1, level = 95)


##12.4 RESULTADOS ----

bayes_ar1_est   = if(exists("pred_ar1_real")) mean(pred_ar1_real) else NA
bayes_ar1_hpd   = if(exists("hpd_ar1")) hpd_ar1 else c(NA, NA)

bayes_arima_est = if(exists("pred_arima_real")) mean(pred_arima_real) else NA
bayes_arima_hpd = if(exists("hpd_arima")) hpd_arima else c(NA, NA)

tabla_comparativa = data.frame(
  Enfoque = c("Bayesiano AR(1)", "Clásico AR(1)", 
              "Bayesiano ARIMA", "Clásico Auto.ARIMA"),
  
  Prediccion_Media = c(bayes_ar1_est, 
                       as.numeric(fore_freq_ar1$mean),
                       bayes_arima_est, 
                       as.numeric(fore_freq_auto$mean)),
  
  Lim_Inf_95 = c(bayes_ar1_hpd[1], 
                 as.numeric(fore_freq_ar1$lower),
                 bayes_arima_hpd[1], 
                 as.numeric(fore_freq_auto$lower)),
  
  Lim_Sup_95 = c(bayes_ar1_hpd[2], 
                 as.numeric(fore_freq_ar1$upper),
                 bayes_arima_hpd[2], 
                 as.numeric(fore_freq_auto$upper))
)

#Calcular Ancho del Intervalo
tabla_comparativa$Ancho_Intervalo = tabla_comparativa$Lim_Sup_95 - tabla_comparativa$Lim_Inf_95

#Redondeo para mostrar limpio en consola
tabla_comparativa[, 2:5] = round(tabla_comparativa[, 2:5], 2)

cat("\n--- TABLA DE DUELO: BAYES vs CLÁSICO ---\n")
print(tabla_comparativa)


##12.5 GRÁFICO VISUAL----

if(exists("pred_ar1_real") & exists("pred_arima_real")){
  
  todos_los_valores = c(pred_ar1_real, pred_arima_real, 
                         as.numeric(fore_freq_auto$lower), as.numeric(fore_freq_auto$upper))
  rango_x = range(todos_los_valores, na.rm=TRUE)
  
  plot(density(pred_arima_real), col = "red", lwd = 3, 
       main = "Comparación: Densidad Bayesiana vs Intervalo Clásico",
       xlab = "Interés de Búsqueda Esperado", 
       xlim = rango_x, ylim = c(0, 0.06))
  
  lines(density(pred_ar1_real), col = "blue", lwd = 3)
  
  abline(v = as.numeric(fore_freq_auto$lower), col = "darkgreen", lty = 2, lwd = 2)
  abline(v = as.numeric(fore_freq_auto$upper), col = "darkgreen", lty = 2, lwd = 2)
  
  
  abline(v = as.numeric(fore_freq_auto$mean), col = "darkgreen", lwd = 1)
  
  legend("topright", 
         legend = c("Bayesiano ARIMA", "Bayesiano AR(1)", "Clásico ARIMA (IC 95%)"),
         col = c("red", "blue", "darkgreen"), 
         lwd = c(3, 3, 2), lty = c(1, 1, 2), bty = "n")
  
  cat("\nInterpretación Visual:\n")
  cat("- Las curvas (Rojo/Azul) muestran toda la incertidumbre Bayesiana.\n")
  cat("- Las líneas punteadas (Verde) son los límites que te daría un software tradicional.\n")
  cat("- Si la curva roja es más estrecha que las líneas verdes, Bayes ganó en precisión.\n")
}


#Test de Gelman----

library(coda)

##Extraemos SOLO los parámetros (phi y tau)----
out_diagnostico_final = coda.samples(mod_paes_arp, 
                                      variable.names = c("phi", "tau"), 
                                      n.iter = 5000)


plot(out_diagnostico_final)


gelman.diag(out_diagnostico_final)


#Anexo----

par(mfrow=c(1,2)) 
acf(diff_paes, main="ACF de PAES Diferenciada")
pacf(diff_paes, main="PACF de PAES Diferenciada")
par(mfrow=c(1,1)) #Resetear


residuales = vec_real_full - vec_arima_final
residuales = na.omit(residuales) 

par(mfrow=c(1,2))
hist(residuales, main="Histograma de Residuales", xlab="Error", col="gray")
qqnorm(residuales, main="QQ-Plot de Residuales"); qqline(residuales, col="red")
par(mfrow=c(1,1))

