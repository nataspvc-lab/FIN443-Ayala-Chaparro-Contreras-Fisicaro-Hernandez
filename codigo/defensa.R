# =====================================================================
# FIN443 · E2 · MODIFICACIÓN EN VIVO (corre en segundos)
# ---------------------------------------------------------------------
# Repite el test de contagio de Forbes-Rigobon para UNA crisis, con los
# mismos parámetros y la misma semilla que main.R. Con las ventanas por
# defecto reproduce EXACTAMENTE las filas de resultados/forbes_rigobon.csv.
#
# Uso (desde la raíz del repositorio):
#   Rscript codigo/defensa.R EVENTO [sesiones_crisis] [sesiones_pre] [ruta_base]
# Ejemplos:
#   Rscript codigo/defensa.R Lehman              -> ventanas de parametros.R
#   Rscript codigo/defensa.R Lehman 60           -> crisis de 60 sesiones
#   Rscript codigo/defensa.R Lehman 30 250       -> 250 sesiones previas
#   Rscript codigo/defensa.R 2025-04-02          -> crisis NUEVA en esa fecha
#   Rscript codigo/defensa.R COVID 30 120 datos/base_nueva.csv
# Para cambios más grandes (período, mercados, crisis, réplicas): editar
# codigo/parametros.R y correr Rscript codigo/main.R (~1 minuto).
# =====================================================================

local({
  find_root <- function() {
    arg <- grep("^--file=", commandArgs(), value = TRUE)
    if (length(arg)) return(dirname(dirname(normalizePath(sub("^--file=", "", arg[1L]), winslash = "/"))))
    for (fr in rev(sys.frames())) if (!is.null(fr$ofile)) return(dirname(dirname(normalizePath(fr$ofile, winslash = "/"))))
    if (file.exists(file.path("codigo", "defensa.R"))) return(normalizePath("."))
    if (basename(getwd()) == "codigo") return(normalizePath(".."))
    stop("Ejecute desde la carpeta del repositorio.")
  }
  root <- find_root()
  source(file.path(root, "codigo", "parametros.R"), local = TRUE)
  source(file.path(root, "codigo", "analisis_fin443.R"), local = TRUE)
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  options(scipen = 999, width = 160)

  args <- commandArgs(trailingOnly = TRUE)
  if (!length(args) || length(args) > 4L) {
    stop("Uso: Rscript codigo/defensa.R EVENTO|AAAA-MM-DD [sesiones_crisis] [sesiones_pre] [ruta_base]\n",
         "Eventos disponibles: ", paste(CRISIS$evento, collapse = ", "))
  }
  n_crisis <- if (length(args) >= 2L) as.integer(args[[2L]]) else PARAMETROS$ventana_crisis
  n_pre <- if (length(args) >= 3L) as.integer(args[[3L]]) else PARAMETROS$ventana_pre
  if (length(args) == 4L) PARAMETROS$archivo_datos <- args[[4L]]
  if (is.na(n_crisis) || is.na(n_pre) || n_crisis < 10L || n_pre < 30L) stop("Ventanas invalidas.")

  # Crisis del catálogo o crisis nueva por fecha
  if (args[[1L]] %in% CRISIS$evento) {
    event <- CRISIS[CRISIS$evento == args[[1L]], , drop = FALSE]
  } else {
    d <- suppressWarnings(as.Date(args[[1L]], format = "%Y-%m-%d"))
    if (is.na(d)) stop("Evento desconocido: ", args[[1L]], ". Use un nombre de CRISIS o una fecha AAAA-MM-DD.")
    event <- data.frame(evento = paste0("Nueva_", args[[1L]]), fecha = d, tipo_shock = "Nuevo",
                        mercado_origen = "Ambas", stringsAsFactors = FALSE)
  }

  smp <- prepare_sample(PARAMETROS, root, strict_input = (length(args) == 4L))
  event <- validate_events(event, smp$dates, smp$markets, n_pre, n_crisis)
  # Mismo nombre de escenario que main.R -> misma semilla -> mismos números
  scen <- if (n_pre == PARAMETROS$ventana_pre && n_crisis == PARAMETROS$ventana_crisis) {
    "USD_ajustado_principal"
  } else if (n_pre == PARAMETROS$ventana_pre && n_crisis == PARAMETROS$ventana_crisis_rob) {
    "USD_ajustado_crisis_larga"
  } else "USD_ajustado_defensa"

  t0 <- Sys.time()
  res <- contrast_scenario(scen, smp$dates, smp$x, smp$f, event, n_pre, n_crisis,
                           PARAMETROS$bloque_diario, PARAMETROS$replicas_bootstrap,
                           PARAMETROS$semilla, PARAMETROS$alfa, weekly = FALSE)
  out <- file.path(root, "resultados_defensa")
  dir.create(out, showWarnings = FALSE)
  path <- file.path(out, sprintf("FR_%s_pre%d_crisis%d.csv", event$evento, n_pre, n_crisis))
  utils::write.csv(res, path, row.names = FALSE, fileEncoding = "UTF-8")

  a <- PARAMETROS$alfa
  cat("\n=== [B7] Forbes-Rigobon:", event$evento, "(", format(event$fecha), ") | Escenario:", scen, "===\n")
  cat("Ventanas:", n_pre, "sesiones antes |", n_crisis, "sesiones de crisis | Semilla:", PARAMETROS$semilla, "\n")
  cat("Cambio medio de correlacion (bruto):    ", sprintf("%.4f", mean(res$cambio_bruto)), "\n")
  cat("Cambio medio corregido por FR:          ", sprintf("%.4f", mean(res$cambio_FR)), "\n")
  cat("Pares con p FR <", a, "(sin ajuste):        ", sum(res$p_FR < a), "de", nrow(res), "\n")
  cat("Pares con contagio FR (Holm en la crisis):", sum(res$p_FR_Holm_crisis < a), "de", nrow(res), "\n")
  cat("Pares con p bootstrap <", a, ":             ", sum(res$p_FR_bootstrap < a), "de", nrow(res), "\n")
  print(res[, c("mercado_a", "mercado_b", "r_antes", "r_crisis", "cambio_FR", "p_FR", "p_FR_Holm_crisis",
                "p_FR_bootstrap", "alerta_var_cae")], digits = 4, row.names = FALSE)
  cat(sprintf("\nBloque: [B7] codigo/analisis_fin443.R | Tabla: %s  (%.1f segundos)\n",
              path, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
})
