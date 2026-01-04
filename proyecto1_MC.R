# Modelo 3: Llegadas por franjas horarias
# Extiende el modelo básico original cambiando el ritmo de llegadas que va variando
# a lo largo del día:
# - La tasa de llegada cambia según la franja.
# - Aplicaremos Inferencia Estadística vía Monte Carlo.
# - Realizamos intervalos de confianza y utilizamos métodos reducción de varianza

generar_exp = function(n, lambda) {
  u = runif(n)
  return(-log(u) / lambda)
}

# λ por franja horaria (tiempo en minutos desde las 11:00)
lambda_llegada = function(TM) {
  if (TM < 120) {1.65}        # 11-13
  else if (TM < 240) {1.05} # 13-15
  else if (TM < 480) {1.45} # 15-19
  else {0.75}               # 19-21
}


# Probabilidades para tamaños de grupo
prob_grupos = c(0.05, 0.20, 0.25, 0.25, 0.10, 0.08, 0.07)
Tmax = 600; DS = 2.75

# Subrutina de llegada
Llegada = function(N, n, TM, TANT, SUMA, SUMAcola, TS, DS, Tmax) {
  
  grupo = sample(1:7, 1, prob = prob_grupos)
  cola = ifelse((N+n)<12, N, max(N-12,0))
  SUMAcola = SUMAcola + cola * (TM - TANT)
  
  N = N + grupo
  
  if (TS == Inf && N + n >= 12) {
    TS = TM + DS
  }
  
  if (TM < Tmax - 60) {         # si todavía falta más de 60 min
    DL = generar_exp(1,lambda_llegada(TM))
    TL = TM + DL
  } else {
    TL = Inf                    # en la ultima hora cierro llegadas
  }
  
  SUMA = SUMA + (N - grupo) * (TM - TANT)
  TANT = TM
  
  return(c(N, SUMA, SUMAcola, TS, TL, TANT))
}

# Subrutina de final de servicio
Servicio = function(N1, N2, atend1, atend2, TM, TANT, SUMA1, SUMA2, 
                    SUMAcola1, SUMAcola2, DS, Tmax) {
  
  FP_atend = min(N1, 12); N1 = N1 - FP_atend; atend1 = atend1 + FP_atend
  G_atend  = min(N2, 12 - FP_atend); N2 = N2 - G_atend; atend2 = atend2 + G_atend
  
  if (N1 + N2 >= 12) {
    TS = TM + DS
  } else if (TM >= (Tmax - 60) && (N1 + N2) > 0) {
    TS = TM + DS          # última parte del día: permitimos viaje con < 12
  } else {
    TS = Inf
  }
  
  SUMA1 = SUMA1 + (N1 + FP_atend) * (TM - TANT)
  SUMA2 = SUMA2 + (N2 + G_atend) * (TM - TANT)
  SUMAcola1 = SUMAcola1 + N1 * (TM - TANT)
  SUMAcola2 = SUMAcola2 + N2 * (TM - TANT)
  TANT = TM
  
  return(c(N1, N2, atend1, atend2, SUMA1, SUMA2, SUMAcola1, SUMAcola2, TS, TANT))
}

# --------- FUNCIÓN: simula un día completo ---------
simular_dia = function(Tmax = 600, DS = 2.75) {
  
  TM = 0; N1 = 0; N2 = 0; SUMA1 = 0; SUMA2 = 0; TANT = 0; TS = Inf
  SUMAcola1 = 0; SUMAcola2 = 0; atend1 = 0; atend2 = 0
  
  DL = generar_exp(1, lambda_llegada(TM)); TL = DL
  
  while (TM < Tmax) {
    
    TM_nuevo = min(TL, TS) # Actualizamos reloj de simulacion
    if (!is.finite(TM_nuevo)) {
      #Actualizamos áreas hasta Tmax y salimos
      SUMA1 = SUMA1 + N1 * (Tmax - TANT)
      SUMA2 = SUMA2 + N2 * (Tmax - TANT)
      SUMAcola1 = SUMAcola1  + N1 * (Tmax - TANT)
      SUMAcola2 = SUMAcola2  + N2 * (Tmax - TANT)
      TM  = Tmax
      break
    } 
    TM = TM_nuevo
    
    if (TM == TL) {  # llegada
      u = runif(1)
      if (u <= 0.1) { # Fast-Pass
        k = Llegada(N1, N2, TM, TANT, SUMA1, SUMAcola1, TS, DS, Tmax)
        N1 = k[1]; SUMA1 = k[2]; SUMAcola1 = k[3]; TS = k[4]; TL = k[5];TANT = k[6]
      } else {        # General
        k = Llegada(N2, N1, TM, TANT, SUMA2, SUMAcola2, TS, DS, Tmax)
        N2 = k[1]; SUMA2 = k[2]; SUMAcola2 = k[3]; TS = k[4]; TL = k[5];TANT = k[6]
      }
    } else {          # fin de servicio
      k = Servicio(N1, N2, atend1, atend2, TM, TANT, SUMA1, SUMA2,
                   SUMAcola1, SUMAcola2, DS, Tmax)
      N1 = k[1]; N2 = k[2]; atend1 = k[3]; atend2 = k[4]
      SUMA1 = k[5]; SUMA2 = k[6]; SUMAcola1 = k[7]; SUMAcola2 = k[8]
      TS = k[9]; TANT = k[10]
    }
  }
  
  # Estadísticos de interés de ese día:
  L_1   = SUMA1 / TM          # nº medio clientes FastPass en sistema
  L_2   = SUMA2 / TM          # nº medio clientes General en sistema
  W_q1  = SUMAcola1 / atend1  # tiempo medio de espera FP
  W_q2  = SUMAcola2 / atend2  # tiempo medio de espera General
  L_total = (SUMA1 + SUMA2) / TM
  atend_total = atend1 + atend2
  
  return(c(L_1 = L_1, W_q1 = W_q1, L_2 = L_2, W_q2 = W_q2, 
           L_total = L_total, atend_total = atend_total))
}

set.seed(1)     # semilla para la simulación Monte Carlo
N = 365         # nº de días simulados

# Cada columna será una réplica de simular un día
resultados = replicate(N, simular_dia())

alpha = 0.05

medias = apply(resultados, 1, mean, na.rm = TRUE)
# Calcula la media de cada fila (suma valores y divide entre 365) e ignora NA
sds = apply(resultados, 1, sd, na.rm = TRUE)
# Calcula la desviacion tipica de cada fila e ignora NA
IC_inf = medias - qnorm(1-alpha/2)*sds/sqrt(N)
IC_sup = medias + qnorm(1-alpha/2)*sds/sqrt(N)
# Intervalo de confianza al 95%

datos = cbind(media = medias, sd = sds, IC_inf = IC_inf, IC_sup = IC_sup)

W_q2 = resultados["W_q2", ] # extraemos fila completa que indica W_q2 (365 valores)

hist(W_q2,
     breaks = 10,
     col = "skyblue",
     border = "white",
     main = "Distribución Monte Carlo de W_q2 (Tiempo de espera - General)",
     xlab = "W_q2 (minutos)"
)
abline(v = medias[4], col = "red", lwd = 2)


# Reducción de varianza para los tiempos de espera generales (W_q2):


# Variable de interés y de control
Y = resultados["W_q2", ]          # tiempos medios de espera general por día
X = resultados["atend_total", ]   # nº de clientes atendidos por día

# Parámetros para la variable de control
mu_X = mean(X)  # aproximación de E[X]

cov_YX = cov(Y, X)
var_X = var(X)
c = cov_YX / var_X

Y_cv = Y - c*(X - mu_X)

# Varianzas aproximadas de los dos estimadores
sd(Y)
sd(Y_cv)


mean_Y_cv <- mean(Y_cv, na.rm = TRUE)
sd_Y_cv   <- sd(Y_cv,   na.rm = TRUE)

IC_inf_cv <- mean_Y_cv - qnorm(1-alpha/2)* sd_Y_cv / sqrt(N)
IC_sup_cv <- mean_Y_cv + qnorm(1-alpha/2)* sd_Y_cv / sqrt(N)

mean_Y_cv
IC_inf_cv
IC_sup_cv