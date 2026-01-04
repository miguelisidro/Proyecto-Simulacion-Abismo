set.seed(1)

generar_exp = function(n, lambda) {
  u = runif(n)
  -log(u) / lambda
}

# λ por franja horaria (tiempo en minutos desde las 11:00)
lambda_llegada = function(TM) {
  if (TM < 120) {1.65}      # 11-13
  else if (TM < 240) {1.05} # 13-15
  else if (TM < 480) {1.45} # 15-19
  else {0.75}               # 19-21
}

# Probabilidades para tamaños de grupo 1–7
prob_grupos = c(0.05, 0.20, 0.25, 0.25, 0.10, 0.08, 0.07)

Tmax = 600      # 10 horas (11:00–21:00)
DS   = 2.75     # duración del viaje

# Subrutina de llegada (devuelvo tambien el tamaño del grupo que llega):
Llegada = function(N, n, TM, TANT, SUMA, SUMAcola, TS) {
  
  grupo = sample(1:7, 1, prob = prob_grupos)
  cola = ifelse((N+n)<12, N, max(N-12,0))
  SUMAcola = SUMAcola + cola * (TM - TANT)
  
  N = N + grupo
  
  if (TS == Inf && N + n >= 12) {
    TS = TM + DS
  }
  
  if (TM < Tmax - 60) {  # dejamos de admitir llegadas 1h antes
    lam = lambda_llegada(TM)
    DL  = generar_exp(1, lam)
    TL  = TM + DL
  } else {
    TL = Inf
  }
  
  SUMA = SUMA + (N - grupo) * (TM - TANT)
  TANT = TM
  
  c(N, SUMA, SUMAcola, TS, TL, TANT, grupo)
}

# Subrutina de servicio con prioridad RELATIVA:
# cada plaza: 70% FP y 30% General (si hay de ambos)
Servicio = function(N1, N2, atend1, atend2, TM, TANT,
                    SUMA1, SUMA2, SUMAcola1, SUMAcola2,
                    p_fp = 0.7) {
  
  FP_atend = 0; G_atend  = 0
  
  for (s in 1:12) {
    if (N1 > 0 && N2 > 0) {
      if (runif(1) <= p_fp) {
        N1 = N1 - 1; FP_atend = FP_atend + 1
      } else {
        N2 = N2 - 1; G_atend = G_atend + 1
      }
    } else if (N1 > 0) {
      # solo FastPass
      N1 = N1 - 1; FP_atend = FP_atend + 1
    } else if (N2 > 0) {
      # solo General
      N2 = N2 - 1; G_atend = G_atend + 1
    } else {
      break
    }
  }
  
  atend1 = atend1 + FP_atend; atend2 = atend2 + G_atend
  
  # Programar siguiente final de servicio
  if (N1 + N2 >= 12) {
    TS <- TM + DS
  } else if (TM >= (Tmax - 60) && (N1 + N2) > 0) {
    TS <- TM + DS
  } else {
    TS <- Inf
  }
  
  # Actualizar áreas
  SUMA1 = SUMA1 + (N1 + FP_atend) * (TM - TANT)
  SUMA2 = SUMA2 + (N2 + G_atend)  * (TM - TANT)
  SUMAcola1 = SUMAcola1 + N1 * (TM - TANT)
  SUMAcola2 = SUMAcola2 + N2 * (TM - TANT)
  TANT = TM
  
  c(N1, N2, atend1, atend2, SUMA1, SUMA2, SUMAcola1, SUMAcola2, TS, TANT, G_atend)
}


# Simulación de 1 día y tiempos de espera por hora:

TM = 0; N1 = 0; N2 = 0
SUMA1 = 0; SUMA2 = 0; SUMAcola1 = 0; SUMAcola2 = 0
TANT = 0; TS = Inf
atend1 = 0; atend2 = 0

n_franjas = 10  # 11-12,...,20-21

# suma de tiempos de espera G que llegaron en cada hora
suma_esperas_h = rep(0, n_franjas) # vector de ceros (dim 10)

# nº clientes G que llegaron en cada hora y han sido atendidos
num_clientes_h = rep(0, n_franjas) 

# vector donde guardo el instante de llegada de cada cliente
tiempos_lleg_general = numeric(0) # vector vacio

# genero la primera llegada (TM = 0)
DL = generar_exp(1, lambda_llegada(0)); TL = DL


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
  
  if (TM == TL) {
    # LLEGADA 
    u = runif(1)
    if (u <= 0.1) {  # FastPass
      k = Llegada(N1, N2, TM, TANT, SUMA1, SUMAcola1, TS)
      N1 = k[1]; SUMA1 = k[2]; SUMAcola1 = k[3]
      TS  = k[4]; TL = k[5]; TANT = k[6]
      # grupo_FP = k[7]
      
    } else {  # General
      k = Llegada(N2, N1, TM, TANT, SUMA2, SUMAcola2, TS)
      N2 = k[1]; SUMA2 = k[2]; SUMAcola2 = k[3]
      TS  = k[4]; TL = k[5]; TANT = k[6]; grupo_G = k[7]
      
      # guardo los tiempos de llegada tantas veces como el nº de personas que hayan llegado
      tiempos_lleg_general = c(tiempos_lleg_general, rep(TM, grupo_G))
    }
    
  } else {
    # FIN DE SERVICIO 
    k = Servicio(N1, N2, atend1, atend2, TM, TANT, SUMA1, SUMA2, SUMAcola1, SUMAcola2)
    N1 = k[1]; N2 = k[2]; atend1 = k[3]; atend2 = k[4]; SUMA1 = k[5]; SUMA2 = k[6]
    SUMAcola1 = k[7]; SUMAcola2 = k[8]; TS = k[9]; TANT = k[10]; G_atend = k[11]
    
    # si se ha atendido al menos a 1 General y hay al menos una llegada registrada:
    if (G_atend > 0 && length(tiempos_lleg_general) > 0) {
      
      t_inicio_servicio = TM - DS # instante en el que empezo el viaje
      
      # tiempos de llegada de los clientes atendidos en ese viaje
      lleg_serv = tiempos_lleg_general[1:G_atend] 
      
      # tiempo de espera en cola de los clientes que acaban de ser atendidos
      esperas = t_inicio_servicio - lleg_serv
      
      # elimino los tiempos de llegada de los clientes que acaban de ser atendidos
      # y solo contengo los tiempos de llegadas generales que siguen en la cola
      tiempos_lleg_general = tiempos_lleg_general[-(1:G_atend)]
      
      # me indica la franja horaria en la que llego el cliente:
      # franja = 1: 11-12, franja = 2: 12-13...
      franja  = floor(lleg_serv / 60) + 1
      
      # franja es un vector que me indica en que franja horaria ha llegado cada
      # cliente que ha sido atendido
      # utilizo unique porque quiero ir franja por franja y si mas de un cliente
      # llega en la misma franja el bucle va a ser redundante
      for (h in unique(franja)) {
        ind_h = which(franja == h)  # posiciones de los clientes de la franja h
        # sumo las esperas de los clientes de la franja h
        suma_esperas_h[h] = suma_esperas_h[h] + sum(esperas[ind_h])
        # sumo el nº de clientes atendidos de la franja h
        num_clientes_h[h] = num_clientes_h[h] + length(ind_h)
      }
    }
  }
}

# Media de esperas de los clientes generales según la hora en la que llegaron
W_q2_h = ifelse(num_clientes_h > 0,suma_esperas_h / num_clientes_h,NA)
W_q2_global = mean(W_q2_h, na.rm = TRUE)
W_q1_global = SUMAcola1 / atend1


# Gráfico con la curva de tiempos medios por hora

horas_mid = seq(11.5, 20.5, by = 1) # puntos en el eje x donde se colocarán las medias

plot(horas_mid, W_q2_h,type = "o", lwd = 2, pch = 16,xlab = "Hora del día",
     ylab = "Tiempo promedio de espera general (min)",
     main = "Tiempo medio de espera general por hora",xaxt = "n", xlim = c(11, 21))


axis(1, seq(11, 21, by = 1), labels = paste0(11:21, ":00"))

# Línea horizontal con la media global de espera
abline(h = W_q2_global, col = "red", lty = 2, lwd = 1)


