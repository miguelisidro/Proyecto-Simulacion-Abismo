# Aplicaremos Inferencia Estadística vía Monte Carlo al Modelo 2

set.seed(1)

generar_exp = function(n, lambda) {
  u = runif(n)
  return(-log(u) / lambda)
}

generar_weibull = function(n, alpha, beta) {
  scale = 1/beta 
  u <- runif(n)
  x <- scale * (-log(1-u))^(1/alpha)
  return(x)
}

generar_beta = function(n, a, b) {
  f_beta = function(x) dbeta(x, a, b)
  f_U = function(x) dunif(x, 0, 1)
  
  x_grid = seq(0, 1, length.out = 100)
  c = max(f_beta(x_grid))
  
  muestrax = numeric(0)
  contador = 0
  
  while(length(muestrax) < n) {
    y = runif(1)
    u = runif(1)
    if(u <= f_beta(y)/(c * f_U(y))) {
      muestrax = c(muestrax, y)
    }
    contador = contador + 1
  }
  return(muestrax)
}

# Probabilidades para tamaños de grupo
prob_grupos = c(0.05, 0.20, 0.25, 0.25, 0.10, 0.08, 0.07)
Tmax = 600; DS = 2.75

# Subrutina de llegada (con cierre de cola en caso de avería)
Llegada = function(N, n, TM, TANT, SUMA, SUMAcola, TS, averia) {
  
  # 1) Actualizar áreas antes de cambiar N (estado durante [TANT, TM])
  cola <- ifelse((N + n) < 12, N, max(N - 12, 0))
  SUMAcola <- SUMAcola + cola * (TM - TANT)
  SUMA <- SUMA + N * (TM - TANT)      # clientes del tipo actual en el sistema
  
  # 2) Si hay avería: se rechaza la llegada (no se incorpora al sistema)
  if (averia == 1) {
    # Programar la siguiente llegada igualmente
    if (TM < Tmax - 60) {
      DL <- generar_exp(1, 1.38)
      TL <- TM + DL
    } else {
      TL <- Inf
    }
    
    TANT <- TM
    return(c(N, SUMA, SUMAcola, TS, TL, TANT))
  }
  
  # 3) Si NO hay avería: procesar llegada normal
  grupo <- sample(1:7, 1, prob = prob_grupos)
  N <- N + grupo
  
  # Programar servicio si procede
  if (is.infinite(TS) && (N + n >= 12)) {
    TS <- TM + DS
  }
  
  # Programar siguiente llegada
  if (TM < Tmax - 60) {
    DL <- generar_exp(1, 1.38)
    TL <- TM + DL
  } else {
    TL <- Inf
  }
  
  TANT <- TM
  return(c(N, SUMA, SUMAcola, TS, TL, TANT))
}

# Subrutina de final de servicio
Servicio = function(N1, N2, atend1, atend2, TM, TANT, SUMA1, SUMA2, 
                    SUMAcola1, SUMAcola2) {
  
  FP_atend = min(N1, 12); N1 = N1 - FP_atend; atend1 = atend1 + FP_atend
  G_atend  = min(N2, 12 - FP_atend); N2 = N2 - G_atend; atend2 = atend2 + G_atend
  
  if (N1 + N2 >= 12) {
    TS = TM + DS
  } else if (TM >= (Tmax-60) && (N1 + N2) > 0) {
    TS = TM + DS 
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

# Subrutina de averia
Averia = function(N1, N2, TM, TANT, SUMA1, SUMA2, 
                  SUMAcola1, SUMAcola2, TS) {
  
  SUMA1 = SUMA1 + N1 * (TM - TANT)
  SUMA2 = SUMA2 + N2 * (TM - TANT)
  if (is.finite(TS)) {
    cola_total = max(N1+N2-12, 0)
    cola1 = cola_total * N1/(N1 + N2)
    cola2 = cola_total * N2/(N1 + N2)
    SUMAcola1 = SUMAcola1 + cola1 * (TM - TANT)
    SUMAcola2 = SUMAcola2 + cola2 * (TM - TANT)
  } else {
    SUMAcola1 = SUMAcola1 + N1 * (TM - TANT)
    SUMAcola2 = SUMAcola2 + N2 * (TM - TANT)
  }
  TANT = TM
  
  # Se genera duración de la reparación
  x = generar_beta(1, 3, 3)
  dur_rep = 60 + (180 - 60)*x
  
  Trep = TM + dur_rep   # instante fin reparación
  TS = TS + dur_rep  # desplazamos fin de servicio si estaba programado
  Tfallo = Inf
  
  return(c(SUMA1, SUMA2, SUMAcola1, SUMAcola2,
           TANT, TS, Trep, Tfallo, dur_rep))
}


# Subrutina fin de reparacion:
Reparacion = function(N1, N2, TM, TS, TANT, SUMA1, SUMA2, 
                      SUMAcola1, SUMAcola2) {
  SUMA1 = SUMA1 + N1 * (TM - TANT)
  SUMA2 = SUMA2 + N2 * (TM - TANT)
  
  if (is.finite(TS)) {
    cola_total = max(N1+N2-12, 0)
    cola1 = cola_total * N1/(N1 + N2)
    cola2 = cola_total * N2/(N1 + N2)
    SUMAcola1 = SUMAcola1 + cola1 * (TM - TANT)
    SUMAcola2 = SUMAcola2 + cola2 * (TM - TANT)
  } else {
    SUMAcola1 = SUMAcola1 + N1 * (TM - TANT)
    SUMAcola2 = SUMAcola2 + N2 * (TM - TANT)
    if ((N1 + N2 >= 12) || (TM >= (Tmax - 60) && (N1 + N2) > 0)) {
      TS = TM + DS
    }
  }
  
  TANT = TM
  Trep = Inf
  
  return(c(SUMA1, SUMA2, SUMAcola1, SUMAcola2,
           TANT, TS, Trep))
}



# FUNCIÓN: simula un día completo con posibilidad de 1 avería

simular_dia_averia = function(i,Tmax = 600, DS = 2.75) {
  
  TM = 0; N1 = 0; N2 = 0; SUMA1 = 0; SUMA2 = 0; TANT = 0; TS = Inf
  SUMAcola1 = 0; SUMAcola2 = 0; atend1 = 0; atend2 = 0
  
  num_averias = 0; dur_rep = 0; averia = 0
  Tfallo = generar_weibull(1,2,2.4*10^(-5)*sqrt(i/5))    # primera averia
  Trep = Inf
  
  DL = generar_exp(1,1.38); TL = DL
  
  while (TM < Tmax) {
    
    TM_nuevo = min(TL, TS, Tfallo, Trep)
    if (!is.finite(TM_nuevo) || TM_nuevo > Tmax) {
      #Actualizamos áreas hasta Tmax y salimos
      SUMA1 = SUMA1 + N1 * (Tmax - TANT)
      SUMA2 = SUMA2 + N2 * (Tmax - TANT)
      SUMAcola1 = SUMAcola1  + N1 * (Tmax - TANT)
      SUMAcola2 = SUMAcola2  + N2 * (Tmax - TANT)
      TM  = Tmax
      break
    } 
    TM = TM_nuevo
    
    if (TM == Tfallo) {
      k = Averia(N1, N2, TM, TANT, SUMA1, SUMA2, SUMAcola1, SUMAcola2, TS) 
      SUMA1 = k[1]; SUMA2 = k[2]; SUMAcola1 = k[3]; SUMAcola2 = k[4]
      TANT = k[5]; TS = k[6]; Trep = k[7]; Tfallo = k[8]; dur_rep = k[9]
      averia  = 1; num_averias = 1
      
    } else if (TM == Trep) {
      k = Reparacion(N1, N2, TM, TS, TANT, SUMA1, SUMA2, SUMAcola1, SUMAcola2)
      SUMA1 = k[1]; SUMA2 = k[2]; SUMAcola1 = k[3]; SUMAcola2 = k[4]
      TANT = k[5]; TS = k[6]; Trep = k[7]; Tfallo = k[8]
      averia = 0
      
    } else if (TM == TL) {
      u = runif(1)
      if (u <= 0.1) {
        k = Llegada(N1, N2, TM, TANT, SUMA1, SUMAcola1, TS, averia)
        N1 = k[1]; SUMA1 = k[2]; SUMAcola1 = k[3]; TS = k[4]; TL = k[5]; TANT = k[6]
      } else {
        k = Llegada(N2, N1, TM, TANT, SUMA2, SUMAcola2, TS, averia)
        N2 = k[1]; SUMA2 = k[2]; SUMAcola2 = k[3]; TS = k[4]; TL = k[5]; TANT = k[6]
      }
      
    } else if (TM == TS) {
      k = Servicio(N1, N2, atend1, atend2, TM, TANT, SUMA1, SUMA2, SUMAcola1, SUMAcola2)
      N1 = k[1]; N2 = k[2]; atend1 = k[3]; atend2 = k[4]; SUMA1 = k[5]; SUMA2 = k[6]
      SUMAcola1 = k[7]; SUMAcola2 = k[8]; TS = k[9]; TANT = k[10]
    }
  }
  
  # Estadísticos de interés de ese día:
  L_1   = SUMA1 / TM          # nº medio clientes FastPass en sistema
  L_2   = SUMA2 / TM          # nº medio clientes General en sistema
  W_q1  = SUMAcola1 / atend1  # tiempo medio de espera FP
  W_q2  = SUMAcola2 / atend2  # tiempo medio de espera General
  L_total = (SUMA1 + SUMA2) / TM
  atend_total = atend1 + atend2
  
  # devolvemos estadísticas + avería (nº y duración si hubo)
  return(c(L_1 = L_1, W_q1 = W_q1, L_2 = L_2, W_q2 = W_q2, L_total = L_total,
    atend_total = atend_total, num_averias = num_averias, dur_rep = dur_rep))
}

N = 365   # días simulados

resultados_av = matrix(NA, nrow = 8, ncol = N)
rownames(resultados_av) = c("L_1","W_q1","L_2","W_q2","L_total","atend_total",
                             "num_averias","dur_rep")

i_usado = 1  

for (j in 1:N) {
  res = simular_dia_averia(i = i_usado, Tmax = Tmax, DS = DS)
  resultados_av[, j] = res
  
  if (res["num_averias"] == 1) {
    i_usado = 1       
  } else {
    i_usado = i_usado + 1
  }
}


# Estadísticos de cola (para media, sd, IC)
estadisticos = resultados_av[c("L_1","W_q1","L_2","W_q2","L_total","atend_total"), ]

medias_av = apply(estadisticos, 1, mean, na.rm = TRUE)
sds_av  = apply(estadisticos, 1, sd, na.rm = TRUE)

alpha = 0.05
IC_inf_av = medias_av - qnorm(1-alpha/2)*sds_av/sqrt(N)
IC_sup_av = medias_av + qnorm(1-alpha/2)*sds_av/sqrt(N)

datos = cbind(media = medias_av, sd = sds_av, IC_inf = IC_inf_av, IC_sup = IC_sup_av)


num_averias_MC = resultados_av["num_averias", ]
dur_rep_MC = resultados_av["dur_rep", ]

# nº total de averías en el año simulado
total_averias = sum(num_averias_MC)

# media de duración de reparación (solo sobre días en que hubo avería)
if (total_averias > 0) {
  media_duracion_rep = sum(dur_rep_MC) / total_averias
} else {
  media_duracion_rep = NA
}

cat("Número total de averías en", N, "días:", total_averias, "\n")
cat("Duración media de una reparación (minutos):", media_duracion_rep, "\n")

W_q2_av = resultados_av["W_q2", ]
hist(W_q2_av, breaks = 10, col = "skyblue", main = "W_q2 con averías", xlab = "W_q2 (min)")
abline(v = medias_av["W_q2"], col = "red", lwd = 2)

# Días en los que se producen averias 
dias_con_averia = which(num_averias_MC == 1)

length(dias_con_averia)  # nº total de averias

W_q2_dias_averia = resultados_av["W_q2", dias_con_averia]

media_W_q2_dias_averia = mean(W_q2_dias_averia, na.rm = TRUE)
cat("Tiempo medio de espera (General) en días con avería:", 
    media_W_q2_dias_averia, "min\n")

W_q1_dias_averia = resultados_av["W_q1", dias_con_averia]
media_W_q1_dias_averia = mean(W_q1_dias_averia, na.rm = TRUE)
cat("Tiempo medio de espera (FastPass) en días con avería:", 
    media_W_q1_dias_averia, "min\n")


dias_sin_averia = which(num_averias_MC == 0)

media_W_q2_sin_averia = mean(resultados_av["W_q2", dias_sin_averia], na.rm = TRUE)
media_W_q1_sin_averia = mean(resultados_av["W_q1", dias_sin_averia], na.rm = TRUE)

cat("Tiempo medio de espera (General) en días SIN avería:", 
    media_W_q2_sin_averia, "min\n")
cat("Tiempo medio de espera (FastPass) en días SIN avería:", 
    media_W_q1_sin_averia, "min\n")


