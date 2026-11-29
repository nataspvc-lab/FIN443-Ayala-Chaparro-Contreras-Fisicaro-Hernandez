# =====================================================================
# FIN443 · E2 · PUNTO DE ENTRADA ÚNICO
# ---------------------------------------------------------------------
# Desde la raíz del repositorio:   Rscript codigo/main.R
# En RStudio: abrir este archivo y apretar "Source" (funciona desde
# cualquier carpeta: el script ubica solo la raíz del proyecto).
# Opcional: Rscript codigo/main.R datos/otra_base.csv  (otra base, mismo formato)
#
# Genera en resultados/:
#   - todas las tablas (.csv) y figuras (.png) del informe
#   - numeros_informe.csv: cada cifra del informe con su línea de código
#   - bitacora_ejecucion.txt: qué se leyó, qué se limpió, parámetros, sesión de R
# Los parámetros están en codigo/parametros.R
# =====================================================================

local({
  # ---- Ubicar la raíz del proyecto (sin rutas propias) ----
  find_root <- function() {
    arg <- grep("^--file=", commandArgs(), value = TRUE)
    if (length(arg)) return(dirname(dirname(normalizePath(sub("^--file=", "", arg[1L]), winslash = "/"))))
    for (fr in rev(sys.frames())) {                     # cuando se usa source() / botón Source
      if (!is.null(fr$ofile)) return(dirname(dirname(normalizePath(fr$ofile, winslash = "/"))))
    }
    if (file.exists(file.path("codigo", "main.R"))) return(normalizePath("."))
    if (file.exists("main.R") && basename(getwd()) == "codigo") return(normalizePath(".."))
    stop("No se encontro la raiz del proyecto. Ejecute desde la carpeta del repositorio.")
  }
  root <- find_root()
  code_dir <- file.path(root, "codigo")

  source(file.path(code_dir, "parametros.R"), local = TRUE)
  source(file.path(code_dir, "analisis_fin443.R"), local = TRUE)

  args <- if (interactive()) character() else commandArgs(trailingOnly = TRUE)
  if (length(args) > 1L) stop("Uso: Rscript codigo/main.R [ruta_a_base]")
  strict_in <- length(args) == 1L
  if (strict_in) PARAMETROS$archivo_datos <- args[[1L]]

  options(scipen = 999, width = 160)
  run_fin443(PARAMETROS, CRISIS, root = root,
             code_file = file.path(code_dir, "analisis_fin443.R"),
             strict_input = strict_in)
})
