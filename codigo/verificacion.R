# =====================================================================
# FIN443 · E2 · VERIFICACIÓN (no es parte de la corrida oficial)
# ---------------------------------------------------------------------
# Comprueba los cálculos clave por un SEGUNDO CAMINO o con datos
# SIMULADOS cuya respuesta se conoce. Correr desde la raíz:
#   Rscript codigo/verificacion.R
# Cada prueba imprime OK o FALLA. Sirve para la sección "Validación".
# =====================================================================

local({
  find_root <- function() {
    arg <- grep("^--file=", commandArgs(), value = TRUE)
    if (length(arg)) return(dirname(dirname(normalizePath(sub("^--file=", "", arg[1L]), winslash = "/"))))
    for (fr in rev(sys.frames())) if (!is.null(fr$ofile)) return(dirname(dirname(normalizePath(fr$ofile, winslash = "/"))))
    if (file.exists(file.path("codigo", "verificacion.R"))) return(normalizePath("."))
    if (basename(getwd()) == "codigo") return(normalizePath(".."))
    stop("Ejecute desde la carpeta del repositorio.")
  }
  root <- find_root()
  source(file.path(root, "codigo", "parametros.R"), local = TRUE)
  source(file.path(root, "codigo", "analisis_fin443.R"), local = TRUE)
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(PARAMETROS$semilla)
  res <- list()
  check <- function(name, ok, detail = "") {
    cat(sprintf("[%s] %s %s\n", if (isTRUE(ok)) "OK   " else "FALLA", name, detail))
    res[[name]] <<- isTRUE(ok)
  }
  smp <- prepare_sample(PARAMETROS, root)
  x <- smp$x

  # [V1] DCC vectorizado = DCC con loop día por día (versión original)
  loop_negloglik <- function(z, target, ab) {
    n <- nrow(z); q <- target; c0 <- (1 - sum(ab)) * target; loss <- 0
    for (i in seq_len(n)) {
      d <- 1 / sqrt(diag(q)); r <- q * tcrossprod(d); diag(r) <- 1
      u <- chol(r); v <- backsolve(u, z[i, ], transpose = TRUE)
      loss <- loss + 2 * sum(log(diag(u))) + sum(v^2)
      if (i < n) q <- c0 + ab[1L] * tcrossprod(z[i, ]) + ab[2L] * q
    }
    loss / n
  }
  m <- fit_dcc(x)
  z <- dcc_path(m, x)$z
  difs <- vapply(list(c(0.02, 0.97), c(0.05, 0.90), m$ab), function(ab) {
    abs(dcc_negloglik(z, m$target, ab) - loop_negloglik(z, m$target, ab))
  }, numeric(1L))
  check("V1 DCC vectorizado = loop", max(difs) < 1e-8, sprintf("(max dif %.2e)", max(difs)))

  # [V2] GARCH: varianza con filter = recursión escrita a mano
  g <- fit_garch(x[, 1L]); e <- x[, 1L] - g$mu
  h <- numeric(length(e)); h[1L] <- g$h0
  for (t in 2:length(e)) h[t] <- (1 - sum(g$ab)) * g$h0 + g$ab[1L] * e[t - 1L]^2 + g$ab[2L] * h[t - 1L]
  check("V2 GARCH filter = recursion", max(abs(h - g$h)) < 1e-8)

  # [V3] Forbes-Rigobon con datos SIMULADOS: misma relación antes y en la
  # crisis, solo sube la varianza del país fuente. La correlación bruta
  # sube, pero la corregida debe volver a la de antes (FR, 2002, sec. I).
  n0 <- 20000L; n1 <- 20000L; beta <- 0.5
  xs0 <- stats::rnorm(n0); xs1 <- stats::rnorm(n1, sd = 3)
  ys0 <- beta * xs0 + stats::rnorm(n0); ys1 <- beta * xs1 + stats::rnorm(n1)
  fe <- fr_effect(cbind(xs0, ys0), cbind(xs1, ys1), matrix(c(1L, 2L), 2L))
  check("V3a correlacion bruta sube con mas volatilidad", fe["raw", 1L] > 0.2,
        sprintf("(cambio bruto %.3f)", fe["raw", 1L]))
  check("V3b correccion FR elimina el alza espuria", abs(fe["fr_a", 1L]) < 0.02,
        sprintf("(cambio FR %.4f)", fe["fr_a", 1L]))

  # [V4] Test de Fisher: bajo H0 (sin cambio), ~5 % de rechazos al 5 %
  pv <- replicate(4000L, {
    a <- matrix(stats::rnorm(120L * 2L), ncol = 2L); b <- matrix(stats::rnorm(30L * 2L), ncol = 2L)
    fisher_p(stats::cor(b)[1L, 2L], stats::cor(a)[1L, 2L], 30L, 120L)
  })
  check("V4 tamano del test de Fisher ~ 5%", abs(mean(pv < 0.05) - 0.05) < 0.015,
        sprintf("(rechazo %.3f)", mean(pv < 0.05)))

  # [V5] Canal cambiario: identidad r_usd = r_local + s y suma de aportes
  check("V5a identidad r_usd = r_local + fx", max(abs(smp$x - smp$local - smp$fx)[-1L, ]) < 1e-8)
  dec <- currency_equity_decomposition(smp$dates, smp$x, smp$local, smp$fx,
                                       CRISIS[1L, ], PARAMETROS$ventana_pre, PARAMETROS$ventana_crisis)
  check("V5b aportes suman la correlacion en USD", max(abs(dec$pairs$suma_aportes_menos_total)) < 1e-10)

  # [V6] Mínima varianza: sin restricción activa = fórmula cerrada S^-1 1 / 1'S^-1 1
  # (min_variance suma 1e-8 a la diagonal para estabilidad numérica; se replica aquí)
  S <- matrix(c(0.04, 0.006, 0.004, 0.006, 0.05, 0.005, 0.004, 0.005, 0.06), 3L)
  sup <- do.call(c, lapply(1:3, function(k) utils::combn(3L, k, simplify = FALSE)))
  w_cf <- solve(S + diag(1e-8, 3L), rep(1, 3L)); w_cf <- w_cf / sum(w_cf)
  check("V6 min_variance = formula cerrada", max(abs(min_variance(S, sup) - w_cf)) < 1e-10)

  # [V7] Diebold-Yilmaz: filas de la tabla suman 100 %; con mercados
  # independientes (simulados) el spillover debe ser cercano a 0
  ind <- matrix(stats::rnorm(3000L * 4L), ncol = 4L, dimnames = list(NULL, paste0("M", 1:4)))
  sp <- var_gfevd(ind, 2L, 10L)
  check("V7a filas GFEVD suman 1", max(abs(rowSums(sp$theta) - 1)) < 1e-12)
  check("V7b spillover ~ 0 con mercados independientes", sp$total < 2, sprintf("(%.2f%%)", sp$total))

  # [V8] Correlación de excedencia: con datos normales simulados, la cola
  # negativa y la positiva deben ser parecidas (simetría de la normal)
  zn <- matrix(stats::rnorm(200000L), ncol = 2L) %*% chol(matrix(c(1, 0.5, 0.5, 1), 2L))
  colnames(zn) <- c("A", "B")
  ex <- exceedance_correlations(zn, 1, 100000L, 1L)
  check("V8 excedencia simetrica bajo normalidad", abs(ex$asimetria_neg_menos_pos) < 0.03,
        sprintf("(asimetria %.3f)", ex$asimetria_neg_menos_pos))

  # [V9] Escenario semanal: la semana del evento no contamina la ventana pre
  wk <- weekly_panel(smp$dates, smp$x, smp$f)
  ev_covid <- CRISIS[CRISIS$evento == "COVID", , drop = FALSE]
  fr_wk <- contrast_scenario("USD_ajustado_semanal", wk$dates, wk$x, wk$f, ev_covid,
                             PARAMETROS$semanas_pre, PARAMETROS$semanas_crisis,
                             PARAMETROS$bloque_semanal, 0L, PARAMETROS$semilla,
                             PARAMETROS$alfa, weekly = TRUE)
  check("V9 semanal excluye semana parcial del evento de ventana pre",
        all(fr_wk$antes_hasta + 6L < ev_covid$fecha[1L]),
        sprintf("(pre hasta %s < ancla %s)", format(fr_wk$antes_hasta[1L]), format(ev_covid$fecha[1L])))

  # [V10] Ingesta robusta: BOM UTF-8, ISO con 'T', desorden y NA tratados con LOCF
  df_dirty <- smp$panel$data[1:360, c("fecha", paste0(smp$markets, "_ret_usd"),
                                      paste0(smp$markets, "_ret_local"),
                                      paste0(smp$markets, "_precio_usd"),
                                      paste0(smp$markets, "_precio_local"),
                                      paste0(smp$markets, "_tc"),
                                      "SP500_ret", "SP500_precio", "VIX"), drop = FALSE]
  names(df_dirty)[1L] <- "\ufefffecha"
  df_dirty[[1L]] <- paste0(format(df_dirty[[1L]], "%Y-%m-%d"), "T16:00:00Z")
  m1 <- smp$markets[1L]
  p_true <- df_dirty[[paste0(m1, "_precio_usd")]][51L]
  p_prev <- df_dirty[[paste0(m1, "_precio_usd")]][49L]
  df_dirty[[paste0(m1, "_precio_usd")]][50L] <- NA
  df_dirty[[paste0(m1, "_precio_local")]][50L] <- NA
  df_dirty[[paste0(m1, "_tc")]][50L] <- NA
  df_dirty[[paste0(m1, "_ret_usd")]][50:51] <- NA
  df_dirty[[paste0(m1, "_ret_local")]][50:51] <- NA
  df_dirty <- df_dirty[sample(nrow(df_dirty)), , drop = FALSE]
  p_clean <- read_fin443(df_dirty, min_obs = 300L)
  check("V10 BOM + ISO-T + desorden + LOCF reconstruye exactamente",
        !anyNA(p_clean$usd) && abs(p_clean$usd[50L, m1]) < 1e-12 &&
        abs(p_clean$usd[51L, m1] - 100 * log(p_true / p_prev)) < 1e-10,
        sprintf("(imputados=%d, desordenadas=%d)",
                p_clean$cleaning$total_na_imputados, p_clean$cleaning$filas_desordenadas_corregidas))

  # [V11] Corsetti-Pericoli-Sbracia (2005): con lambda0 = lambda1 = 0 coincide con FR
  rho_test <- c(0.25, 0.45, 0.70)
  del_test <- c(0.50, 2.00, 5.00)
  phi_cps0 <- cps_benchmark_corr(rho_test, del_test, 0, 0)
  phi_fr   <- rho_test * sqrt((1 + del_test) / (1 + del_test * rho_test^2))
  check("V11 CPS con lambda=0 coincide con umbral FR", max(abs(phi_cps0 - phi_fr)) < 1e-12,
        sprintf("(max dif %.2e)", max(abs(phi_cps0 - phi_fr))))

  # [V12] Estimador HAC Newey-West reproduce exactamente coeficientes OLS
  set.seed(11L)
  X_hac <- cbind(Intercepto = 1, x1 = stats::rnorm(250L), x2 = stats::rnorm(250L))
  y_hac <- drop(X_hac %*% c(0.5, 1.2, -0.8)) + stats::rnorm(250L, sd = 0.4)
  hac <- ols_hac(y_hac, X_hac)
  ols_ref <- stats::lm.fit(X_hac, y_hac)$coefficients
  check("V12 ols_hac reproduce coeficientes OLS con vcov positiva",
        max(abs(hac$coefficients - ols_ref)) < 1e-10 && all(is.finite(diag(hac$vcov))) && all(diag(hac$vcov) > 0),
        sprintf("(max dif %.2e)", max(abs(hac$coefficients - ols_ref))))

  # [V13] Bekaert et al. (2014): deteccion exacta de contagio en gamma_US simulado
  set.seed(22L)
  n_sim <- 600L
  dts_sim <- seq.Date(as.Date("2020-01-01"), by = "day", length.out = n_sim)
  sp_sim <- stats::rnorm(n_sim, sd = 1)
  vx_sim <- 20 + stats::rnorm(n_sim, sd = 1)
  dvx_sim <- c(0, diff(log(vx_sim)))
  f_sim <- cbind(SP500 = sp_sim, dlogVIX = dvx_sim)
  cr_win <- seq.int(301L, 360L)
  d_sim <- numeric(n_sim); d_sim[cr_win] <- 1
  u_sim <- cbind(0.6 * sp_sim + 0.6 * (sp_sim * d_sim) + stats::rnorm(n_sim, sd = 0.3),
                 0.6 * sp_sim + stats::rnorm(n_sim, sd = 0.3),
                 0.4 * sp_sim + stats::rnorm(n_sim, sd = 0.3))
  colnames(u_sim) <- c("Pais_Contagio", "Pais_Control", "Pais_Tercero")
  ev_sim <- data.frame(evento = "Crisis_Sim", fecha = dts_sim[301L],
                       tipo_shock = "Global_Sorpresa", mercado_origen = "Ambas",
                       stringsAsFactors = FALSE)
  bek_sim <- bekaert_factor_contagion(dts_sim, u_sim, f_sim, vx_sim, ev_sim, crisis_len = 60L)
  r_c <- bek_sim$factor_models[bek_sim$factor_models$definicion_crisis == "Crisis_Agrupadas", ]
  g1 <- r_c$gamma_Contagio_US[r_c$mercado == "Pais_Contagio"]
  p1 <- r_c$p_Wald_Contagio[r_c$mercado == "Pais_Contagio"]
  g2 <- r_c$gamma_Contagio_US[r_c$mercado == "Pais_Control"]
  check("V13 Bekaert detecta salto de contagio simulado",
        g1 > 0.45 && g1 < 0.75 && p1 < 0.01 && abs(g2) < 0.15,
        sprintf("(gamma_contagio=%.3f, pWald=%.2e, gamma_control=%.3f)", g1, p1, g2))

  cat(sprintf("\nResumen: %d de %d pruebas OK\n", sum(unlist(res)), length(res)))
})
