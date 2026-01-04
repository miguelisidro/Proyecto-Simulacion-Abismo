# Impaciencia de los clientes de tipo General si el tiempo de cola es mayor a
# los 40 minutos hay un 70% de probabilidad de no entrar a la cola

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

# Espera estimada en minutos (aprox) según clientes acumulados
espera_estimada <- function(N_total, DS) {
  en_espera <- max(N_total - 12, 0)
  viajes_espera <- ceiling(en_espera / 12)
  viajes_espera * DS
}

# Subrutina de llegada con impaciencia por GRUPO (solo General)
# Devuelve: ... , entran_grupo (0/1), grupo
Llegada = function(N, n, TM, TANT, SUMA, SUMAcola, TS, impaciente = TRUE) {
  
  grupo = sample(1:7, 1, prob = prob_grupos)
  
  # Actualizar áreas con el estado ANTERIOR
  cola = ifelse((N+n)<12, N, max(N-12,0))
  SUMAcola = SUMAcola + cola * (TM - TANT)
  SUMA     = SUMA     + N   * (TM - TANT)
  
  # --- Impaciencia por grupo (si aplica) ---
  entran_grupo <- 1
  if (impaciente) {
    W_est <- espera_estimada(N + n, DS)
    if (W_est > 40) {
      # entra el grupo completo con prob 0.3, si no se va entero
      entran_grupo <- sample(c(1, 0), size = 1, prob = c(0.3, 0.7))
    }
  }
  
  # Si el grupo entra, se suman todos; si no, no entra nadie
  if (entran_grupo == 1) {
    N = N + grupo
  }
  
  # Programar servicio si procede (solo si hay masa crítica)
  if (TS == Inf && N + n >= 12) {
    TS = TM + DS
  }
  
  # Programar siguiente llegada
  if (TM < Tmax - 60) {  # dejamos de admitir llegadas 1h antes
    lam = lambda_llegada(TM)
    DL  = generar_exp(1, lam)
    TL  = TM + DL
  } else {
    TL = Inf
  }
  
  TANT = TM
  
  # Devuelvo también si entró el grupo (0/1) y el tamaño del grupo
  c(N, SUMA, SUMAcola, TS, TL, TANT, entran_grupo, grupo)
}

# Subrutina de servicio (devuelvo tambien nº generales atendidos):
Servicio = function(N1, N2, atend1, atend2, TM, TANT,
                    SUMA1, SUMA2, SUMAcola1, SUMAcola2) {
  
  FP_atend = min(N1, 12); N1 = N1 - FP_atend; atend1 = atend1 + FP_atend
  G_atend  = min(N2, 12-FP_atend); N2 = N2 - G_atend; atend2 = atend2 + G_atend
  
  if (N1 + N2 >= 12) {
    TS = TM + DS
  } else if (TM >= (Tmax - 60) && (N1 + N2) > 0) {
    TS = TM + DS
  } else {
    TS = Inf
  }
  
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

abandonos_imp_G <- 0   # contador de abandonos por impaciencia (solo General)

n_franjas = 10  # 11-12,...,20-21
suma_esperas_h = rep(0, n_franjas)
num_clientes_h = rep(0, n_franjas)
tiempos_lleg_general = numeric(0)

# primera llegada
DL = generar_exp(1, lambda_llegada(0)); TL = DL

while (TM < Tmax) {
  
  TM_nuevo = min(TL, TS)
  if (!is.finite(TM_nuevo)) {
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
    
    if (u <= 0.1) {  # FastPass (NO impaciente)
      k = Llegada(N1, N2, TM, TANT, SUMA1, SUMAcola1, TS, impaciente = FALSE)
      N1 = k[1]; SUMA1 = k[2]; SUMAcola1 = k[3]
      TS = k[4]; TL = k[5]; TANT = k[6]
      # entran_grupo_FP = k[7]; grupo_FP = k[8]  # siempre entra
      
    } else {  # General (impaciente por grupo)
      k = Llegada(N2, N1, TM, TANT, SUMA2, SUMAcola2, TS, impaciente = TRUE)
      N2 = k[1]; SUMA2 = k[2]; SUMAcola2 = k[3]
      TS = k[4]; TL = k[5]; TANT = k[6]
      entran_grupo_G = k[7]; grupo_G = k[8]
      
      if (entran_grupo_G == 1) {
        tiempos_lleg_general = c(tiempos_lleg_general, rep(TM, grupo_G))
      } else {
        abandonos_imp_G <- abandonos_imp_G + grupo_G
      }
    }
    
  } else {
    # FIN DE SERVICIO
    k = Servicio(N1, N2, atend1, atend2, TM, TANT, SUMA1, SUMA2, SUMAcola1, SUMAcola2)
    N1 = k[1]; N2 = k[2]; atend1 = k[3]; atend2 = k[4]; SUMA1 = k[5]; SUMA2 = k[6]
    SUMAcola1 = k[7]; SUMAcola2 = k[8]; TS = k[9]; TANT = k[10]; G_atend = k[11]
    
    if (G_atend > 0 && length(tiempos_lleg_general) > 0) {
      
      t_inicio_servicio = TM - DS
      lleg_serv = tiempos_lleg_general[1:G_atend]
      esperas = t_inicio_servicio - lleg_serv
      tiempos_lleg_general = tiempos_lleg_general[-(1:G_atend)]
      
      franja  = floor(lleg_serv / 60) + 1
      for (h in unique(franja)) {
        ind_h = which(franja == h)
        suma_esperas_h[h] = suma_esperas_h[h] + sum(esperas[ind_h])
        num_clientes_h[h] = num_clientes_h[h] + length(ind_h)
      }
    }
  }
}

W_q2_h = ifelse(num_clientes_h > 0, suma_esperas_h / num_clientes_h, NA)
W_q2_global = mean(W_q2_h, na.rm = TRUE)
W_q1_global = SUMAcola1 / atend1

cat("Abandonos por impaciencia (General):", abandonos_imp_G, "\n")

horas_mid = seq(11.5, 20.5, by = 1)

plot(horas_mid, W_q2_h, type = "o", lwd = 2, pch = 16,
     xlab = "Hora del día",
     ylab = "Tiempo promedio de espera general (min)",
     main = "Tiempo medio de espera general por hora (FastPass 10%)",
     xaxt = "n", xlim = c(11, 21))

axis(1, seq(11, 21, by = 1), labels = paste0(11:21, ":00"))
abline(h = W_q2_global, col = "red", lty = 2, lwd = 1)
