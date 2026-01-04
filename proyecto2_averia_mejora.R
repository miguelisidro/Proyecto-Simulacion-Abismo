# Cierre de la cola en caso de avería

set.seed(1)

generar_exp = function(n, lambda) {
  u = runif(n)
  return(-log(u) / lambda)
}

generar_weibull = function(n, alpha, beta) {
  scale = 1/beta 
  u = runif(n)
  x = scale * (-log(1-u))^(1/alpha)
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

# Subrutina de llegada
Llegada = function(N, n, TM, TANT, SUMA, SUMAcola, TS, averia) {
  
  grupo = sample(1:7, 1, prob = prob_grupos)
  cola = ifelse((N+n)<12, N, max(N-12,0))
  SUMAcola = SUMAcola + cola * (TM - TANT)
  
  N = N + grupo
  
  if (TS == Inf && N + n >= 12 && averia==0) {
    TS = TM + DS
  }
  
  if (TM < Tmax - 60) {                
    DL = generar_exp(1, 1.38)
    TL = TM + DL
  } else {
    TL = Inf
  }
  
  SUMA = SUMA + (N - grupo) * (TM - TANT)
  TANT = TM
  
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
  SUMAcola1 = SUMAcola1 + N1 * (TM - TANT)
  SUMAcola2 = SUMAcola2 + N2 * (TM - TANT)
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
Reparacion = function(N1, N2, TM, TANT, SUMA1, SUMA2, 
                      SUMAcola1, SUMAcola2) {
  
  SUMA1 = SUMA1 + N1 * (TM - TANT)
  SUMA2 = SUMA2 + N2 * (TM - TANT)
  SUMAcola1 = SUMAcola1 + N1 * (TM - TANT)
  SUMAcola2 = SUMAcola2 + N2 * (TM - TANT)
  TANT = TM
  Trep = Inf
  
  if ((N1 + N2 >= 12) || (TM >= (Tmax - 60) && (N1 + N2) > 0)) {
    TS = TM + DS
  } else {
    TS = Inf
  }
  
  return(c(SUMA1, SUMA2, SUMAcola1, SUMAcola2,
           TANT, TS, Trep))
}



TM = 0; N1 = 0; N2 = 0; SUMA1 = 0; SUMA2 = 0; TANT = 0; Tmax = 600 
TS = Inf; SUMAcola1 = 0; SUMAcola2 = 0; atend1 = 0; atend2 = 0; DS = 2.75

num_averias = 0; dur_rep = 0; averia = 0   # no hay averia
Tfallo = generar_weibull(1, 2, 2.4*10^(-5))  # primera averia
Trep = Inf; ajuste_ultima_hora = FALSE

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
  
  #Al entrar en la última hora, recortar la cola
  if (!ajuste_ultima_hora && TM >= (Tmax - 60)) {
    
    # tiempo que queda hasta el cierre
    tiempo_restante = Tmax - TM 
    # nº de viajes completos que caben
    viajes_restantes = floor(tiempo_restante / DS)
    # capacidad total aún posible
    capacidad_restante = viajes_restantes*12
    # gente que hay ahora mismo en cola 
    en_cola = N1 + N2
    # cuántos NO van a poder montarse
    exceso = max(en_cola - capacidad_restante, 0)
    
    if (exceso > 0) {
      # Primero "echamos" de la cola a los generales
      quitar_G = min(N2, exceso)
      N2 = N2 - quitar_G; exceso = exceso - quitar_G
      
      # Si aún sobra alguien, echamos también FastPass
      if (exceso > 0) {
        quitar_FP = min(N1, exceso)
        N1 = N1 - quitar_FP; exceso = exceso - quitar_FP
      }
    }
    ajuste_ultima_hora = TRUE
  }
  
  if (TM == Tfallo) {
    k = Averia(N1, N2, TM, TANT, SUMA1, SUMA2, SUMAcola1, SUMAcola2, TS) 
    SUMA1 = k[1]; SUMA2 = k[2]; SUMAcola1 = k[3]; SUMAcola2 = k[4]
    TANT = k[5]; TS = k[6]; Trep = k[7]; Tfallo = k[8]; dur_rep = k[9]
    averia  = 1; num_averias = 1
    
  } else if (TM == Trep) {
    k = Reparacion(N1, N2, TM, TANT, SUMA1, SUMA2, SUMAcola1, SUMAcola2)
    SUMA1 = k[1]; SUMA2 = k[2]; SUMAcola1 = k[3]; SUMAcola2 = k[4]
    TANT = k[5]; TS = k[6]; Trep = k[7]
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

cat("Número medio clientes FastPass en el sistema:", SUMA1 / TM, "\n")
cat("Tiempo medio espera clientes FastPass:", SUMAcola1 / atend1, "\n")
cat("Número medio clientes General en el sistema:", SUMA2 / TM, "\n")
cat("Tiempo medio espera clientes General:", SUMAcola2 / atend2, "\n")
cat("Numero medio total de clientes en el sistema:", (SUMA1 + SUMA2) / TM, "\n")

cat("Número de averías en el día:", num_averias, "\n")
if (num_averias == 1) {
  cat("Duración de la reparación (minutos):", dur_rep, "\n")
}
