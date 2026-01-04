# Abandono de los clientes sin atender al cerrar el parque

set.seed(1) # Fijamos semilla e inicializamos datos

generar_exp = function(n, lambda) {
  u = runif(n)
  return(-log(u) / lambda)
}


# Subrutina de llegada
Llegada = function(N, n, TM, TANT, SUMA, SUMAcola, TS) {
  
  # Tamaño del grupo(de 1 a 7)
  prob_grupos = c(0.05, 0.20, 0.25, 0.25, 0.10, 0.08, 0.07)
  grupo = sample(1:7, 1, prob = prob_grupos)
  
  # Personas en cola antes de la llegada
  cola = ifelse((N+n)<12, N, max(N-12,0))
  
  # Área de cola hasta este instante 
  SUMAcola = SUMAcola + cola * (TM - TANT)
  
  # Actualizar N con el tamaño del grupo
  N = N + grupo
  
  # Si ahora hay suficientes para el servicio y no había uno programado
  if (TS == Inf && N + n >= 12) {
    TS = TM + DS
  }
  
  if (TM < Tmax - 60) {                # si todavía falta más de 60 min
    DL = generar_exp(1, 1.38)
    TL = TM + DL
  } else {
    TL = Inf                           # no más llegadas
  }
  
  SUMA = SUMA + (N - grupo) * (TM - TANT)
  TANT = TM
  
  return(c(N, SUMA, SUMAcola, TS, TL, TANT))
}


# Subrutina de final de servicio
Servicio = function(N1, N2, atend1, atend2, TM, TANT, SUMA1, SUMA2, 
                    SUMAcola1, SUMAcola2) {
  
  # Se atiende con prioridad a los Fast-Pass
  FP_atend = min(N1, 12); N1 = N1 -FP_atend; atend1 = atend1 +FP_atend
  
  # Luego al resto
  G_atend = min(N2, 12 -FP_atend); N2 = N2- G_atend; atend2 = atend2 +G_atend
  
  # Programo siguiente final de servicio si hay suficientes personas en cola
  if (N1 + N2 >= 12) {
    TS = TM + DS
  } else if (TM >= (Tmax-60) && (N1 + N2) > 0) {
    # Estamos en la parte final del día: permitimos un viaje con menos de 12
    TS = TM + DS }
  else {TS = Inf}
  
  # Actualizar áreas
  SUMA1 = SUMA1 + (N1 + FP_atend) * (TM - TANT)
  SUMA2 = SUMA2 + (N2 + G_atend) * (TM - TANT)
  SUMAcola1 = SUMAcola1 + N1*(TM - TANT)
  SUMAcola2 = SUMAcola2 + N2*(TM - TANT)
  TANT = TM
  return(c(N1, N2, atend1, atend2, SUMA1, SUMA2, SUMAcola1, SUMAcola2, TS, TANT))
}



TM = 0; N1 = 0; N2 = 0; SUMA1 = 0; SUMA2 = 0; TANT = 0; Tmax = 600; TS = Inf
SUMAcola1 = 0; SUMAcola2 = 0; atend1 = 0; atend2 = 0
DS = 2.75 
ajuste_ultima_hora = FALSE


DL = generar_exp(1,1.38); TL = DL # Generamos el primer evento => una llegada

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
  
  if (TM == TL) { # Ha ocurrido una llegada
    u = runif(1)
    if (u <= 0.1) { # Llegada Fast-Pass
      k = Llegada(N1, N2, TM, TANT, SUMA1, SUMAcola1, TS)
      N1 = k[1]; SUMA1 = k[2]; SUMAcola1 = k[3]; TS = k[4]; TL = k[5]; TANT = k[6]} 
    else { # Llegada general
      k = Llegada(N2, N1, TM, TANT, SUMA2, SUMAcola2, TS)
      N2 = k[1]; SUMA2 = k[2]; SUMAcola2 = k[3]; TS = k[4]; TL = k[5]; TANT = k[6]} 
  } 
  else { # Finalización de servicio
    k = Servicio(N1, N2, atend1, atend2, TM, TANT, SUMA1, SUMA2,SUMAcola1,SUMAcola2)
    N1 = k[1]; N2 = k[2]; atend1 = k[3]; atend2 = k[4]; SUMA1 = k[5]; SUMA2 = k[6]
    SUMAcola1 = k[7]; SUMAcola2 = k[8]; TS = k[9]; TANT = k[10]
  }
}

cat("Número medio clientes FastPass en el sistema:", SUMA1 / TM, "\n")
cat("Tiempo medio espera clientes FastPass:", SUMAcola1 / atend1, "\n")
cat("Número medio clientes General en el sistema:", SUMA2 / TM, "\n")
cat("Tiempo medio espera clientes General:", SUMAcola2 / atend2, "\n")
cat("Numero medio total de clientes en el sistema:", (SUMA1 + SUMA2) / TM, "\n")