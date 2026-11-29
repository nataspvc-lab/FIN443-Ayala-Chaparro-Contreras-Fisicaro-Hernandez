# =====================================================================
# FIN443 · E2 · PARÁMETROS DEL PROYECTO
# ---------------------------------------------------------------------
# Todos los números que definen el análisis están AQUÍ (no hay números
# mágicos en el resto del código). main.R y defensa.R leen este archivo,
# así ambos usan exactamente la misma configuración.
# Para la modificación en vivo: cambiar un valor aquí y volver a correr
#   Rscript codigo/main.R
# =====================================================================

PARAMETROS <- list(

  # ---- [P1] Datos ---------------------------------------------------
  archivo_datos   = file.path("datos", "base_unidas.csv"),  # relativo a la raíz
  fecha_inicio    = NULL,          # ej. "2010-01-01"; NULL = desde el inicio de la base
  fecha_fin       = NULL,          # ej. "2020-12-31"; NULL = hasta el final de la base
  mercados        = NULL,          # ej. c("Brasil", "Chile", "Mexico"); NULL = todos

  # ---- [P2] Correlaciones (Engle, 2002) ------------------------------
  ventana_movil       = 60L,       # sesiones de la correlación móvil
  ventana_factores    = 126L,      # sesiones de la regresión móvil contra S&P 500 y VIX

  # ---- [P3] Contagio (Forbes y Rigobon, 2002) -------------------------
  ventana_pre         = 120L,      # sesiones "tranquilas" antes de cada crisis
  ventana_crisis      = 30L,       # sesiones de crisis (escenario principal)
  ventana_crisis_rob  = 60L,       # robustez: crisis más larga
  semanas_pre         = 52L,       # robustez semanal: semanas antes
  semanas_crisis      = 8L,        # robustez semanal: semanas de crisis
  alfa                = 0.05,      # nivel de significancia

  # ---- [P4] Bootstrap (solo como prueba de robustez) ------------------
  replicas_bootstrap  = 999L,      # réplicas del bootstrap por bloques (robustez)
  bloque_diario       = 5L,        # largo del bloque (sesiones)
  bloque_semanal      = 2L,        # largo del bloque (semanas)
  semilla             = 443L,      # semilla principal (replicabilidad)
  semillas_robustez   = c(1L, 2L),  # otras semillas para medir estabilidad

  # ---- [P5] Colas (Longin y Solnik, 2001; Bae, Karolyi y Stulz, 2003) -
  umbrales_excedencia = c(0.5, 1.0, 1.5),  # en desviaciones estándar
  cuantil_cola        = 0.05,      # 5 % peor (y mejor) de cada mercado
  simulaciones_normal = 200000L,   # sorteos para el benchmark normal

  # ---- [P6] Spillovers (Diebold y Yilmaz, 2012) -----------------------
  rezagos_var         = 2L,        # rezagos del VAR
  horizonte_fevd      = 10L,       # horizonte de la descomposición de varianza
  ventana_spillover   = 250L,      # sesiones de la ventana móvil
  paso_spillover      = 21L,       # cada cuántas sesiones se recalcula

  # ---- [P7] Carteras (DeMiguel et al., 2009) ---------------------------
  ventana_entrenamiento = 500L,    # sesiones iniciales para estimar
  ventana_cov_movil     = 252L,    # sesiones de la covarianza móvil
  costo_bps             = 10,      # costo por rotación, puntos base

  # ---- [P8] Salida ----------------------------------------------------
  carpeta_resultados  = "resultados"
)

# ---- [P9] Catálogo de crisis -----------------------------------------
# tipo_shock sigue la idea de Kaminsky, Reinhart y Végh (2003): separar
# shocks sorpresivos/globales de episodios idiosincráticos de un país.
# mercado_origen: país donde nace el shock ("Ambas" = sin origen claro;
# en ese caso el test exige significancia con cualquiera de los dos
# mercados del par como fuente, es decir, es conservador).
# Para agregar una crisis en vivo, agregar una fila.
CRISIS <- data.frame(
  evento = c("Lehman", "Eurozona", "Taper", "China_Commodities",
             "Arg_PASO", "Estallido", "COVID", "Fed_2022", "Arg_Devaluacion"),
  fecha  = as.Date(c("2008-09-15", "2011-08-05", "2013-05-22", "2015-08-11",
                     "2019-08-12", "2019-10-18", "2020-03-11", "2022-06-13",
                     "2023-12-13")),
  tipo_shock = c("Global_Sorpresa", "Global_Soberano", "Global_Monetario",
                 "Externo_Emergente", "Idiosincratico_Pais", "Idiosincratico_Pais",
                 "Global_Sorpresa", "Global_Monetario", "Idiosincratico_FX"),
  mercado_origen = c("Ambas", "Ambas", "Ambas", "Ambas", "Argentina", "Chile",
                     "Ambas", "Ambas", "Argentina"),
  stringsAsFactors = FALSE
)
