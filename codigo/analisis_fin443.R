# =====================================================================
# FIN443 · E2 · FUNCIONES DEL ANÁLISIS
# Contagio e interdependencia bursátil en América Latina, 2005–2025
# ---------------------------------------------------------------------
# No se ejecuta solo: lo carga codigo/main.R (y codigo/defensa.R).
# Solo usa R base (+ readxl opcional si la base viene en .xlsx).
#
# Mapa de bloques (cada uno con su etiqueta para la defensa):
#   [B1] Lectura y limpieza robusta de la base
#   [B2] Auditoría de datos
#   [B3] Crisis: validación del catálogo
#   [B4] GARCH y DCC-GARCH (Engle, 2002) — versión vectorizada
#   [B5] Correlaciones móviles, DCC y ajuste por factores globales
#   [B6] Canal cambiario (descomposición contable)
#   [B7] Contagio: Forbes y Rigobon (2002), test analítico + bootstrap
#   [B8] Colas: Longin y Solnik (2001) y Bae, Karolyi y Stulz (2003)
#   [B9] Spillovers: Diebold y Yilmaz (2012)
#   [B10] Carteras fuera de muestra (DeMiguel et al., 2009)
#   [B11] Figuras
#   [B12] Registro de números del informe (trazabilidad)
#   [B13] Corrida completa: run_fin443()
# =====================================================================

# ==== [B1] LECTURA Y LIMPIEZA ROBUSTA DE LA BASE ======================
# Detecta separador, formato de números (coma/punto), formato de fechas
# (ISO, dd/mm, mm/dd, seriales de Excel, meses en texto), duplicados,
# desorden, precios <= 0 y huecos. Todo lo que corrige queda contado en
# auditoria_limpieza.csv y auditoria_locf.csv.

find_fin443_input <- function(root = ".") {
  # Prioriza el CSV (no requiere paquetes); el Excel es respaldo.
  candidates <- file.path(root, c(
    "datos/base_unidas.csv", "datos/bases_unidas.csv",
    "datos/base_unidas.xlsx", "datos/bases_unidas.xlsx",
    "base_unidas.csv", "base_unidas.xlsx",
    "FIN443_Contagio/datos/base_unidas.csv", "FIN443_Contagio/datos/base_unidas.xlsx"
  ))
  found <- candidates[file.exists(candidates)]
  if (!length(found)) stop("No se encontro base_unidas.csv ni base_unidas.xlsx en datos/ ni en la raiz.")
  found[1L]
}

as_numeric_clean <- function(x) {
  if (is.numeric(x) && !inherits(x, c("Date", "POSIXt"))) {
    out <- as.double(x)
    out[!is.finite(out)] <- NA_real_
    return(out)
  }
  s <- trimws(as.character(x))
  na_tokens <- c("", "NA", "N/A", "#N/A", "#VALUE!", "#DIV/0!", "NULL", "null",
                 "NaN", "nan", ".", "-", "--", "nd", "ND", "s/d", "S/D")
  s[s %in% na_tokens] <- NA_character_
  has_comma <- grepl(",", s, fixed = TRUE)
  has_dot <- grepl(".", s, fixed = TRUE)
  both <- which(!is.na(s) & has_comma & has_dot)
  if (length(both)) {
    for (idx in both) {
      val <- s[idx]
      last_comma <- max(gregexpr(",", val, fixed = TRUE)[[1L]])
      last_dot <- max(gregexpr(".", val, fixed = TRUE)[[1L]])
      if (last_comma > last_dot) {
        s[idx] <- sub(",", ".", gsub(".", "", val, fixed = TRUE), fixed = TRUE)
      } else {
        s[idx] <- gsub(",", "", val, fixed = TRUE)
      }
    }
  }
  only_comma <- !is.na(s) & has_comma & !has_dot
  if (any(only_comma)) {
    s[only_comma] <- gsub(",", ".", s[only_comma], fixed = TRUE)
  }
  s <- gsub("[^0-9eE+\\.-]", "", s)
  out <- suppressWarnings(as.double(s))
  out[!is.finite(out)] <- NA_real_
  out
}

na_locf_vec <- function(y) {
  y <- as.double(y)
  ok <- is.finite(y)
  if (!any(ok)) return(rep(NA_real_, length(y)))
  idx <- cummax(ifelse(ok, seq_along(y), 0L))
  fill <- idx > 0L & !ok
  if (any(fill)) y[fill] <- y[idx[fill]]
  y
}

normalize_month_tokens <- function(s) {
  replacements <- c(
    "enero" = "01", "ene" = "01", "january" = "01", "jan" = "01",
    "febrero" = "02", "feb" = "02", "february" = "02",
    "marzo" = "03", "mar" = "03", "march" = "03",
    "abril" = "04", "abr" = "04", "april" = "04", "apr" = "04",
    "mayo" = "05", "may" = "05",
    "junio" = "06", "jun" = "06", "june" = "06",
    "julio" = "07", "jul" = "07", "july" = "07",
    "agosto" = "08", "ago" = "08", "august" = "08", "aug" = "08",
    "septiembre" = "09", "setiembre" = "09", "sep" = "09", "set" = "09",
    "september" = "09", "sept" = "09",
    "octubre" = "10", "oct" = "10", "october" = "10",
    "noviembre" = "11", "nov" = "11", "november" = "11",
    "diciembre" = "12", "dic" = "12", "december" = "12", "dec" = "12"
  )
  out <- tolower(s)
  out <- gsub("\\bde\\b", " ", out)
  for (nm in names(replacements)) {
    out <- gsub(paste0("\\b", nm, "\\b"), replacements[[nm]], out)
  }
  out
}

parse_fin443_dates <- function(raw) {
  if (inherits(raw, "Date")) {
    return(list(dates = raw, mode = "Date"))
  }
  if (inherits(raw, "POSIXt")) {
    return(list(dates = as.Date(as.POSIXct(raw), tz = "UTC"), mode = "POSIXt"))
  }
  if (is.numeric(raw)) {
    out <- rep(as.Date(NA), length(raw))
    ok <- is.finite(raw)
    if (any(ok)) {
      v <- raw[ok]
      is_ymd <- v >= 19000101 & v <= 21991231 & abs(v - round(v)) < 1e-6
      is_unix <- v > 1e8 & !is_ymd
      is_excel <- !is_ymd & !is_unix
      res <- rep(as.Date(NA), length(v))
      if (any(is_excel)) res[is_excel] <- as.Date(floor(v[is_excel]), origin = "1899-12-30")
      if (any(is_ymd)) res[is_ymd] <- as.Date(sprintf("%08.0f", v[is_ymd]), format = "%Y%m%d")
      if (any(is_unix)) {
        res[is_unix] <- as.Date(as.POSIXct(v[is_unix], origin = "1970-01-01", tz = "UTC"), tz = "UTC")
      }
      out[ok] <- res
    }
    return(list(dates = out, mode = "numeric_serial"))
  }

  s <- trimws(as.character(raw))
  s[s %in% c("", "NA", "N/A", "#N/A", "NULL", "null", "NaN", ".", "-")] <- NA_character_
  out <- rep(as.Date(NA), length(s))
  valid <- which(!is.na(s))
  if (!length(valid)) return(list(dates = out, mode = "empty"))

  sv <- s[valid]
  # 1. Numeros seriales de Excel o enteros YYYYMMDD guardados como texto
  is_num <- grepl("^-?[0-9]+(\\.[0-9]+)?$", sv)
  if (any(is_num)) {
    nv <- suppressWarnings(as.double(sv[is_num]))
    parsed_num <- rep(as.Date(NA), length(nv))
    ymd_idx <- is.finite(nv) & nv >= 19000101 & nv <= 21991231 & abs(nv - round(nv)) < 1e-6
    xl_idx <- is.finite(nv) & nv >= 10000 & nv <= 95000 & !ymd_idx
    unix_idx <- is.finite(nv) & nv > 1e8 & !ymd_idx
    if (any(ymd_idx)) parsed_num[ymd_idx] <- as.Date(sprintf("%08.0f", nv[ymd_idx]), format = "%Y%m%d")
    if (any(xl_idx)) parsed_num[xl_idx] <- as.Date(floor(nv[xl_idx]), origin = "1899-12-30")
    if (any(unix_idx)) {
      parsed_num[unix_idx] <- as.Date(as.POSIXct(nv[unix_idx], origin = "1970-01-01", tz = "UTC"), tz = "UTC")
    }
    out[valid[is_num]] <- parsed_num
  }

  rem <- which(is.na(out) & !is.na(s))
  if (length(rem)) {
    txt <- normalize_month_tokens(s[rem])
    # Quitar componente horario si viene "YYYY-MM-DDTHH:MM:SS" o "DD/MM/YYYY 00:00"
    txt <- sub("[Tt ][0-9]{1,2}:[0-9]{2}(:[0-9]{2}(\\.[0-9]+)?)?.*$", "", trimws(txt))
    txt <- gsub("[/\\., ]+", "-", trimws(txt))
    txt <- gsub("-+", "-", txt)

    # 2. Formato ISO YYYY-MM-DD
    iso <- grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$", txt)
    if (any(iso)) {
      out[rem[iso]] <- suppressWarnings(as.Date(txt[iso], format = "%Y-%m-%d"))
    }

    # 3. Formatos AA-BB-YYYY o AA-BB-YY (resolver DMY vs MDY de forma inteligente)
    rem2_local <- which(!iso & grepl("^[0-9]{1,2}-[0-9]{1,2}-[0-9]{2,4}$", txt))
    if (length(rem2_local)) {
      parts <- do.call(rbind, strsplit(txt[rem2_local], "-", fixed = TRUE))
      p1 <- as.integer(parts[, 1L])
      p2 <- as.integer(parts[, 2L])
      yr <- as.integer(parts[, 3L])
      yr <- ifelse(yr < 100L, ifelse(yr <= 68L, 2000L + yr, 1900L + yr), yr)

      n_dmy_votes <- sum(p1 > 12L & p2 <= 12L, na.rm = TRUE)
      n_mdy_votes <- sum(p2 > 12L & p1 <= 12L, na.rm = TRUE)
      prefer_mdy <- n_mdy_votes > n_dmy_votes

      day <- ifelse(p1 > 12L & p2 <= 12L, p1,
             ifelse(p2 > 12L & p1 <= 12L, p2,
             if (prefer_mdy) p2 else p1))
      mon <- ifelse(p1 > 12L & p2 <= 12L, p2,
             ifelse(p2 > 12L & p1 <= 12L, p1,
             if (prefer_mdy) p1 else p2))

      built <- sprintf("%04d-%02d-%02d", yr, mon, day)
      out[rem[rem2_local]] <- suppressWarnings(as.Date(built, format = "%Y-%m-%d"))
    }
  }
  list(dates = out, mode = "character_mixed")
}

detect_excel_sheet <- function(path, sheet = NULL) {
  sheets <- readxl::excel_sheets(path)
  if (!is.null(sheet)) {
    if (is.numeric(sheet) && sheet >= 1 && sheet <= length(sheets)) return(sheets[sheet])
    idx <- match(tolower(trimws(sheet)), tolower(trimws(sheets)))
    if (!is.na(idx)) return(sheets[idx])
    stop("No se encontro la hoja '", sheet, "' en ", path)
  }
  idx_base <- match("base", tolower(trimws(sheets)))
  if (!is.na(idx_base)) return(sheets[idx_base])
  for (sh in sheets) {
    hdr <- tryCatch(names(readxl::read_excel(path, sheet = sh, n_max = 2L)),
                    error = function(e) character())
    has_date <- any(tolower(trimws(hdr)) %in% c("fecha", "fechas", "date", "dates", "timestamp", "dia"))
    has_mkt <- any(grepl("_(ret_usd|ret_local|precio_usd|precio_local|tc)$", hdr, ignore.case = TRUE))
    if (has_date && has_mkt) return(sh)
  }
  sheets[1L]
}

read_raw_table <- function(input, sheet = NULL) {
  if (is.data.frame(input)) {
    return(list(data = as.data.frame(input), source_label = "data.frame", sheet = NA_character_,
                md5 = NA_character_))
  }
  if (!is.character(input) || length(input) != 1L || !file.exists(input)) {
    stop("No se encuentra el archivo de entrada: ", input)
  }
  ext <- tolower(tools::file_ext(input))
  md5 <- unname(tools::md5sum(input))
  if (ext %in% c("csv", "txt", "tsv")) {
    first_line <- readLines(input, n = 1L, warn = FALSE)
    sep <- if (ext == "tsv" || grepl("\t", first_line)) {
      "\t"
    } else if (lengths(regmatches(first_line, gregexpr(";", first_line))) >
               lengths(regmatches(first_line, gregexpr(",", first_line)))) {
      ";"
    } else {
      ","
    }
    d <- utils::read.table(input, header = TRUE, sep = sep, quote = "\"",
                           check.names = FALSE, stringsAsFactors = FALSE,
                           comment.char = "", fill = TRUE)
    return(list(data = d, source_label = input, sheet = NA_character_, md5 = md5))
  }
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Instale la dependencia 'readxl' con install.packages('readxl').")
  }
  chosen_sheet <- detect_excel_sheet(input, sheet = sheet)
  d <- as.data.frame(readxl::read_excel(input, sheet = chosen_sheet, guess_max = 100000L))
  list(data = d, source_label = input, sheet = chosen_sheet, md5 = md5)
}

discover_markets <- function(col_names) {
  rx <- "^(.+)_(ret_usd|ret_local|precio_usd|precio_local|tc)$"
  matched <- grep(rx, col_names, value = TRUE)
  prefixes <- unique(sub(rx, "\\1", matched))
  prefixes <- setdiff(prefixes, c("SP500", "VIX", "US", "Global"))
  canonical <- c("Argentina", "Brasil", "Chile", "Colombia", "Mexico", "Peru")
  ordered <- c(intersect(canonical, prefixes), sort(setdiff(prefixes, canonical)))
  ordered
}

read_fin443 <- function(input = find_fin443_input(), sheet = NULL,
                        locf_method = c("niveles_y_locf", "locf_directo"),
                        date_range = NULL, min_obs = 300L) {
  locf_method <- match.arg(locf_method)
  raw_info <- read_raw_table(input, sheet = sheet)
  d <- raw_info$data
  names(d) <- trimws(sub("^(\ufeff|ï»¿)", "", names(d)))
  n_raw_rows <- nrow(d)

  # Identificar columna de fecha de manera flexible
  date_candidates <- c("fecha", "fechas", "date", "dates", "timestamp", "dia", "period")
  date_idx <- which(tolower(names(d)) %in% date_candidates)
  if (!length(date_idx)) {
    stop("No se encontro columna de fecha (ej. 'fecha' o 'date').")
  }
  if (names(d)[date_idx[1L]] != "fecha") {
    names(d)[date_idx[1L]] <- "fecha"
  }

  parsed <- parse_fin443_dates(d$fecha)
  d$fecha <- parsed$dates
  n_invalid_dates <- sum(is.na(d$fecha))
  if (n_invalid_dates > 0L) {
    d <- d[!is.na(d$fecha), , drop = FALSE]
  }
  if (!nrow(d)) stop("Ninguna fecha valida pudo ser interpretada.")

  # Detectar desorden cronologico y ordenar preservando orden relativo en empates
  ord <- order(d$fecha, seq_len(nrow(d)))
  n_unsorted <- sum(ord != seq_len(nrow(d)))
  if (n_unsorted > 0L) {
    d <- d[ord, , drop = FALSE]
  }

  # Limpiar todas las columnas no-fecha a numerico
  num_cols <- setdiff(names(d), "fecha")
  for (cn in num_cols) {
    d[[cn]] <- as_numeric_clean(d[[cn]])
  }

  # Resolver fechas duplicadas conservando la ultima observacion finita de cada fecha
  n_duplicates <- sum(duplicated(d$fecha))
  if (n_duplicates > 0L) {
    split_idx <- split(seq_len(nrow(d)), d$fecha)
    dedup <- lapply(split_idx, function(rows) {
      if (length(rows) == 1L) return(d[rows, , drop = FALSE])
      out_row <- d[rows[length(rows)], , drop = FALSE]
      for (cn in num_cols) {
        vals <- d[[cn]][rows]
        ok <- which(is.finite(vals))
        out_row[[cn]] <- if (length(ok)) vals[ok[length(ok)]] else NA_real_
      }
      out_row
    })
    d <- do.call(rbind, dedup)
    rownames(d) <- NULL
  }

  if (!is.null(date_range)) {
    dr <- as.Date(date_range)
    if (length(dr) == 2L && !anyNA(dr)) {
      d <- d[d$fecha >= min(dr) & d$fecha <= max(dr), , drop = FALSE]
    }
  }

  markets <- discover_markets(names(d))
  if (length(markets) < 2L) {
    stop("Se requieren al menos 2 mercados con sufijos _ret_usd/_precio_usd/_precio_local/_tc.")
  }

  # Auditar NA originales antes de aplicar LOCF
  raw_snapshot <- d
  imputation_records <- list()
  record_imp <- function(col, raw_na, level_locf, price_recon, direct_locf, final_na) {
    imputation_records[[length(imputation_records) + 1L]] <<- data.frame(
      serie = col,
      na_originales = raw_na,
      imputados_locf_nivel = level_locf,
      reconstruidos_desde_nivel = price_recon,
      imputados_locf_directo = direct_locf,
      na_finales = final_na,
      stringsAsFactors = FALSE
    )
  }

  # 1) Sanitizar niveles positivos y reconciliar identidad P_usd = P_local / TC antes de LOCF
  level_patterns <- c(paste0(markets, "_precio_usd"), paste0(markets, "_precio_local"),
                      paste0(markets, "_tc"), "SP500_precio", "VIX")
  present_levels <- intersect(level_patterns, names(d))
  raw_level_na <- setNames(integer(length(present_levels)), present_levels)
  for (cn in present_levels) {
    bad <- is.finite(d[[cn]]) & d[[cn]] <= 0
    if (any(bad)) d[[cn]][bad] <- NA_real_
    raw_level_na[[cn]] <- sum(!is.finite(d[[cn]]))
  }

  for (m in markets) {
    pu <- paste0(m, "_precio_usd")
    pl <- paste0(m, "_precio_local")
    tc <- paste0(m, "_tc")
    has_pu <- pu %in% names(d)
    has_pl <- pl %in% names(d)
    has_tc <- tc %in% names(d)
    if (has_pl && has_tc && !has_pu) {
      d[[pu]] <- ifelse(is.finite(d[[pl]]) & is.finite(d[[tc]]) & d[[tc]] > 0,
                        d[[pl]] / d[[tc]], NA_real_)
      present_levels <- unique(c(present_levels, pu))
      raw_level_na[[pu]] <- sum(!is.finite(d[[pu]]))
    }
    if (has_pu && has_pl && has_tc) {
      miss_pu <- !is.finite(d[[pu]]) & is.finite(d[[pl]]) & is.finite(d[[tc]]) & d[[tc]] > 0
      if (any(miss_pu)) d[[pu]][miss_pu] <- d[[pl]][miss_pu] / d[[tc]][miss_pu]
      miss_pl <- !is.finite(d[[pl]]) & is.finite(d[[pu]]) & is.finite(d[[tc]])
      if (any(miss_pl)) d[[pl]][miss_pl] <- d[[pu]][miss_pl] * d[[tc]][miss_pl]
      miss_tc <- !is.finite(d[[tc]]) & is.finite(d[[pl]]) & is.finite(d[[pu]]) & d[[pu]] > 0
      if (any(miss_tc)) d[[tc]][miss_tc] <- d[[pl]][miss_tc] / d[[pu]][miss_tc]
    }
  }

  # 2) Aplicar LOCF a todas las series en niveles
  for (cn in present_levels) {
    before_na <- sum(!is.finite(d[[cn]]))
    d[[cn]] <- na_locf_vec(d[[cn]])
    after_na <- sum(!is.finite(d[[cn]]))
    record_imp(cn, raw_level_na[[cn]], before_na - after_na, 0L, 0L, after_na)
  }

  # Reconciliar posibles huecos iniciales tras LOCF
  for (m in markets) {
    pu <- paste0(m, "_precio_usd")
    pl <- paste0(m, "_precio_local")
    tc <- paste0(m, "_tc")
    if (all(c(pu, pl, tc) %in% names(d))) {
      miss_pu <- !is.finite(d[[pu]]) & is.finite(d[[pl]]) & is.finite(d[[tc]]) & d[[tc]] > 0
      if (any(miss_pu)) d[[pu]][miss_pu] <- d[[pl]][miss_pu] / d[[tc]][miss_pu]
    }
  }

  # 3) Construir/imputar retornos de mercados y factores con LOCF coherente
  fill_return_series <- function(ret_col, price_col = NULL) {
    y <- if (ret_col %in% names(d)) d[[ret_col]] else rep(NA_real_, nrow(d))
    raw_na <- sum(!is.finite(y))
    n_recon <- 0L
    if (locf_method == "niveles_y_locf" && !is.null(price_col) && price_col %in% names(d)) {
      p <- d[[price_col]]
      can_recon <- which(!is.finite(y) & seq_along(y) > 1L)
      if (length(can_recon)) {
        ok_p <- is.finite(p[can_recon]) & p[can_recon] > 0 &
                is.finite(p[can_recon - 1L]) & p[can_recon - 1L] > 0
        idx_r <- can_recon[ok_p]
        if (length(idx_r)) {
          y[idx_r] <- 100 * log(p[idx_r] / p[idx_r - 1L])
          n_recon <- length(idx_r)
        }
      }
    }
    before_direct <- sum(!is.finite(y))
    y <- na_locf_vec(y)
    after_direct <- sum(!is.finite(y))
    record_imp(ret_col, raw_na, 0L, n_recon, before_direct - after_direct, after_direct)
    y
  }

  for (m in markets) {
    ru <- paste0(m, "_ret_usd")
    rl <- paste0(m, "_ret_local")
    pu <- paste0(m, "_precio_usd")
    pl <- paste0(m, "_precio_local")
    tc <- paste0(m, "_tc")

    has_ru_or_pu <- (ru %in% names(d)) || (pu %in% names(d))
    has_rl_or_pl <- (rl %in% names(d)) || (pl %in% names(d))
    has_tc <- tc %in% names(d)

    if (has_ru_or_pu) d[[ru]] <- fill_return_series(ru, pu)
    if (has_rl_or_pl) d[[rl]] <- fill_return_series(rl, pl)

    # Si falta ret_usd pero existen ret_local y tc, o viceversa, completar por identidad cambiaria
    if (!(ru %in% names(d)) && (rl %in% names(d)) && has_tc) {
      fx_app <- c(0, -100 * diff(log(d[[tc]])))
      d[[ru]] <- na_locf_vec(d[[rl]] + fx_app)
      record_imp(ru, nrow(d), 0L, sum(is.finite(d[[ru]])), 0L, sum(!is.finite(d[[ru]])))
    }
    if (!(rl %in% names(d)) && (ru %in% names(d)) && has_tc) {
      fx_app <- c(0, -100 * diff(log(d[[tc]])))
      d[[rl]] <- na_locf_vec(d[[ru]] - fx_app)
      record_imp(rl, nrow(d), 0L, sum(is.finite(d[[rl]])), 0L, sum(!is.finite(d[[rl]])))
    }
    if (!(rl %in% names(d)) && (ru %in% names(d))) {
      d[[rl]] <- d[[ru]]
      record_imp(rl, nrow(d), 0L, nrow(d), 0L, sum(!is.finite(d[[rl]])))
    }
  }

  if (!("SP500_ret" %in% names(d)) && !("SP500_precio" %in% names(d))) {
    stop("Falta 'SP500_ret' (o 'SP500_precio' para reconstruirlo).")
  }
  if (!("VIX" %in% names(d))) {
    stop("Falta la columna 'VIX'.")
  }
  d$SP500_ret <- fill_return_series("SP500_ret", "SP500_precio")

  usd_cols <- paste0(markets, "_ret_usd")
  local_cols <- paste0(markets, "_ret_local")
  missing_req <- setdiff(c(usd_cols, local_cols, "SP500_ret", "VIX"), names(d))
  if (length(missing_req)) {
    stop("No fue posible construir las columnas requeridas: ", paste(missing_req, collapse = ", "))
  }

  # 4) Recortar unicamente filas iniciales previas a la primera observacion valida comun (pre-LOCF)
  core_mat <- as.matrix(d[c(usd_cols, local_cols, "SP500_ret", "VIX")])
  row_complete <- rowSums(!is.finite(core_mat)) == 0L & d$VIX > 0
  if (!any(row_complete)) {
    stop("No existen filas con observaciones simultaneamente validas tras LOCF.")
  }
  first_valid <- which(row_complete)[1L]
  n_trimmed_leading <- first_valid - 1L
  if (n_trimmed_leading > 0L) {
    d <- d[seq.int(first_valid, nrow(d)), , drop = FALSE]
    raw_snapshot <- raw_snapshot[seq.int(min(first_valid, nrow(raw_snapshot)), nrow(raw_snapshot)), , drop = FALSE]
    rownames(d) <- NULL
  }

  if (nrow(d) < min_obs) {
    stop("Muestra insuficiente (", nrow(d), " filas; minimo requerido = ", min_obs, ").")
  }

  x <- as.matrix(d[usd_cols])
  l <- as.matrix(d[local_cols])
  colnames(x) <- colnames(l) <- markets
  if (any(!is.finite(x)) || any(!is.finite(l))) {
    stop("Persisten valores no finitos inesperados tras LOCF.")
  }

  # 5) Retornos cambiarios (apreciacion de la moneda local frente al USD: s_t = -100 * dlog(TC_t))
  #    Se cumple exactamente: r_usd = r_local + s_t
  tc_cols <- paste0(markets, "_tc")
  has_all_tc <- all(tc_cols %in% names(d))
  fx <- NULL
  tc_mat <- NULL
  if (has_all_tc) {
    tc_mat <- as.matrix(d[tc_cols])
    colnames(tc_mat) <- markets
    if (all(is.finite(tc_mat)) && all(tc_mat > 0)) {
      fx <- matrix(NA_real_, nrow(d), length(markets), dimnames = list(NULL, markets))
      fx[1L, ] <- x[1L, ] - l[1L, ]
      if (nrow(d) > 1L) {
        fx[-1L, ] <- -100 * diff(log(tc_mat))
      }
      fx <- apply(fx, 2L, na_locf_vec)
    }
  }
  if (is.null(fx)) {
    # Respaldo exacto por identidad contable r_usd - r_local
    fx <- x - l
    colnames(fx) <- markets
  }

  log_vix <- log(d$VIX)
  dlog_vix <- c(NA_real_, 100 * diff(log_vix))
  if (locf_method == "locf_directo" && length(dlog_vix) > 1L && !is.finite(dlog_vix[1L])) {
    # Mantener convencion estandar de primera diferencia salvo que se pida relleno posterior
    dlog_vix[-1L] <- na_locf_vec(dlog_vix[-1L])
  }
  f <- cbind(SP500 = d$SP500_ret, dlogVIX = dlog_vix)
  vix_level <- d$VIX

  imp_df <- do.call(rbind, imputation_records)
  cleaning_summary <- data.frame(
    fuente = raw_info$source_label,
    hoja = ifelse(is.na(raw_info$sheet), "CSV/Tabla", raw_info$sheet),
    metodo_locf = locf_method,
    modo_fechas = parsed$mode,
    filas_brutas = n_raw_rows,
    fechas_invalidas_eliminadas = n_invalid_dates,
    filas_desordenadas_corregidas = n_unsorted,
    fechas_duplicadas_colapsadas = n_duplicates,
    filas_iniciales_recortadas_pre_locf = n_trimmed_leading,
    filas_finales = nrow(d),
    total_na_imputados = sum(imp_df$imputados_locf_nivel + imp_df$reconstruidos_desde_nivel +
                             imp_df$imputados_locf_directo),
    mercados_detectados = paste(markets, collapse = ", "),
    tiene_columnas_tc = has_all_tc,
    md5_base = ifelse(is.na(raw_info$md5), "", raw_info$md5),
    stringsAsFactors = FALSE
  )

  list(
    data = d,
    raw_snapshot = raw_snapshot,
    dates = d$fecha,
    markets = markets,
    usd = x,
    local = l,
    fx = fx,
    tc = tc_mat,
    factors = f,
    vix = vix_level,
    has_tc = has_all_tc,
    imputation = imp_df,
    cleaning = cleaning_summary
  )
}

# ==== [B2] AUDITORIA DE DATOS ========================================
# Estadisticas por serie, identidades de precios/retornos y de tipo de cambio.
audit_fin443 <- function(panel, markets = panel$markets) {
  d <- panel$data
  usd_m <- panel$usd[, markets, drop = FALSE]
  loc_m <- panel$local[, markets, drop = FALSE]
  fx_m <- panel$fx[, markets, drop = FALSE]
  fx_labeled <- fx_m
  colnames(fx_labeled) <- paste0(markets, "_fx_aprec_usd")
  x <- cbind(usd_m, loc_m, fx_labeled, panel$factors, VIX_nivel = panel$vix)
  labels <- c(
    paste0(markets, "_ret_usd"),
    paste0(markets, "_ret_local"),
    paste0(markets, "_fx_aprec_usd"),
    colnames(panel$factors),
    "VIX"
  )
  imp_map <- setNames(
    panel$imputation$imputados_locf_nivel + panel$imputation$reconstruidos_desde_nivel +
      panel$imputation$imputados_locf_directo,
    panel$imputation$serie
  )
  na_orig_map <- setNames(panel$imputation$na_originales, panel$imputation$serie)

  series <- do.call(rbind, lapply(seq_len(ncol(x)), function(j) {
    y <- x[, j]
    lbl <- labels[j]
    ok <- which(is.finite(y))
    lo <- if (length(ok)) ok[which.min(y[ok])] else NA_integer_
    hi <- if (length(ok)) ok[which.max(y[ok])] else NA_integer_
    y_ok <- y[ok]
    m_val <- if (length(y_ok)) mean(y_ok) else NA_real_
    s_val <- if (length(y_ok) > 1L) stats::sd(y_ok) else NA_real_
    z_c <- if (is.finite(s_val) && s_val > 0) (y_ok - m_val) / s_val else rep(0, length(y_ok))
    skew <- if (length(z_c) > 2L) mean(z_c^3) else NA_real_
    kurt <- if (length(z_c) > 3L) mean(z_c^4) else NA_real_
    jb_stat <- if (is.finite(skew) && is.finite(kurt)) {
      length(y_ok) * (skew^2 / 6 + (kurt - 3)^2 / 24)
    } else {
      NA_real_
    }
    jb_p <- if (is.finite(jb_stat)) stats::pchisq(jb_stat, df = 2L, lower.tail = FALSE) else NA_real_
    lb_p <- if (length(y_ok) > 15L) stats::Box.test(y_ok, lag = 10L, type = "Ljung-Box")$p.value else NA_real_
    arch_p <- if (length(y_ok) > 15L) {
      stats::Box.test((y_ok - m_val)^2, lag = 10L, type = "Ljung-Box")$p.value
    } else {
      NA_real_
    }

    data.frame(
      serie = lbl,
      observaciones = length(ok),
      invalidas = sum(!is.finite(y)),
      na_originales = if (lbl %in% names(na_orig_map)) unname(na_orig_map[[lbl]]) else 0L,
      imputadas_locf = if (lbl %in% names(imp_map)) unname(imp_map[[lbl]]) else 0L,
      ceros = sum(y_ok == 0),
      media = m_val,
      desv_est = s_val,
      asimetria = skew,
      curtosis = kurt,
      p_JarqueBera = jb_p,
      p_LjungBox_10 = lb_p,
      p_ARCH_LjungBox_10 = arch_p,
      minimo = if (!is.na(lo)) y[lo] else NA_real_,
      fecha_minimo = if (!is.na(lo)) d$fecha[lo] else as.Date(NA),
      maximo = if (!is.na(hi)) y[hi] else NA_real_,
      fecha_maximo = if (!is.na(hi)) d$fecha[hi] else as.Date(NA),
      stringsAsFactors = FALSE
    )
  }))

  candidates <- c(
    setNames(paste0(markets, "_precio_usd"), paste0(markets, "_ret_usd")),
    setNames(paste0(markets, "_precio_local"), paste0(markets, "_ret_local")),
    SP500_ret = "SP500_precio"
  )
  price_list <- lapply(names(candidates), function(key) {
    p_col <- candidates[[key]]
    if (!(p_col %in% names(d)) || !(key %in% names(d))) return(NULL)
    p <- d[[p_col]]
    if (is.null(p) || !is.numeric(p)) return(NULL)
    ok <- is.finite(p) & p > 0
    i <- which(head(ok, -1L) & tail(ok, -1L)) + 1L
    i <- i[is.finite(d[[key]][i])]
    drift <- if (length(i)) abs(d[[key]][i] - 100 * log(p[i] / p[i - 1L])) else numeric()
    data.frame(
      serie = key,
      tramos = length(i),
      precio_invalido = sum(!ok),
      discrepancias = sum(drift > 1e-6),
      error_maximo = if (length(drift)) max(drift) else 0,
      stringsAsFactors = FALSE
    )
  })
  # Auditoria adicional de identidad cambiaria P_usd = P_local / TC
  fx_audit <- lapply(markets, function(m) {
    pu <- d[[paste0(m, "_precio_usd")]]
    pl <- d[[paste0(m, "_precio_local")]]
    tc <- d[[paste0(m, "_tc")]]
    if (is.null(pu) || is.null(pl) || is.null(tc)) return(NULL)
    ok <- is.finite(pu) & is.finite(pl) & is.finite(tc) & pu > 0 & pl > 0 & tc > 0
    rel_err <- if (any(ok)) abs(pu[ok] - pl[ok] / tc[ok]) / pu[ok] else numeric()
    ret_err <- abs((usd_m[, m] - loc_m[, m]) - fx_m[, m])
    data.frame(
      serie = paste0(m, "_identidad_FX"),
      tramos = sum(ok),
      precio_invalido = sum(!ok),
      discrepancias = sum(rel_err > 1e-6) + sum(ret_err[-1L] > 1e-6),
      error_maximo = max(c(0, rel_err, ret_err[-1L]), na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  })
  price <- do.call(rbind, c(price_list, fx_audit))
  list(series = series, prices = price, cleaning = panel$cleaning, imputation = panel$imputation)
}


# ==== [B3] CRISIS: VALIDACIÓN DEL CATÁLOGO ============================
# Usa solo las crisis que tienen ventana completa dentro de la muestra.
# Si ninguna cabe (por ejemplo, si el profe entrega otro período), el
# código se DETIENE con un mensaje claro: no inventa crisis.
validate_events <- function(catalog, dates, markets, n_pre, n_crisis) {
  need <- c("evento", "fecha", "tipo_shock", "mercado_origen")
  miss <- setdiff(need, names(catalog))
  if (length(miss)) stop("Faltan columnas en CRISIS: ", paste(miss, collapse = ", "))
  catalog$fecha <- as.Date(catalog$fecha)
  if (anyNA(catalog$fecha)) stop("Hay fechas de crisis invalidas en CRISIS.")
  if (anyDuplicated(catalog$evento)) stop("Hay nombres de crisis repetidos en CRISIS.")
  # Si el país de origen no está en la base, se trata como "Ambas" (conservador)
  catalog$mercado_origen <- ifelse(catalog$mercado_origen %in% markets,
                                   catalog$mercado_origen, "Ambas")
  ok <- vapply(catalog$fecha, function(a) {
    sum(dates < a) >= n_pre && sum(dates >= a) >= n_crisis
  }, logical(1L))
  dropped <- catalog$evento[!ok]
  if (!any(ok)) {
    stop("Ninguna crisis de CRISIS tiene ", n_pre, " sesiones previas y ", n_crisis,
         " de crisis dentro de la muestra (", min(dates), " a ", max(dates), ").")
  }
  out <- catalog[ok, , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "descartadas") <- dropped
  out
}

event_rows <- function(dates, anchor, n_pre, n_crisis) {
  pre <- utils::tail(which(dates < anchor), n_pre)
  crisis <- utils::head(which(dates >= anchor), n_crisis)
  if (length(pre) != n_pre || length(crisis) != n_crisis) {
    stop("Ventana incompleta alrededor de ", anchor)
  }
  list(pre = pre, crisis = crisis)
}

# ==== [B3b] INFERENCIA ROBUSTA HAC (NEWEY-WEST) =======================
# Kernel de Bartlett con rezago automatico de Newey-West (1987, 1994) para
# regresiones sobre series diarias de correlaciones y factores (Chiang et al.,
# 2007; Bekaert et al., 2014, 2016).
ginv_fallback <- function(A, tol = 1e-10) {
  sv <- svd(A)
  pos <- sv$d > max(tol * sv$d[1L], 0)
  if (!any(pos)) return(matrix(0, nrow(A), ncol(A)))
  sv$v[, pos, drop = FALSE] %*% ((1 / sv$d[pos]) * t(sv$u[, pos, drop = FALSE]))
}

ols_hac <- function(y, X, lag = NULL) {
  y <- as.double(y)
  X <- as.matrix(X)
  if (is.null(colnames(X))) colnames(X) <- paste0("V", seq_len(ncol(X)))
  ok <- is.finite(y) & rowSums(!is.finite(X)) == 0L
  y <- y[ok]
  X <- X[ok, , drop = FALSE]
  n <- length(y)
  k <- ncol(X)
  fit <- stats::lm.fit(X, y)
  beta <- fit$coefficients
  names(beta) <- colnames(X)
  beta[!is.finite(beta)] <- 0
  u <- y - drop(X %*% beta)
  if (is.null(lag)) lag <- max(1L, floor(4 * (n / 100)^(2 / 9)))
  XtX <- crossprod(X)
  XtX_inv <- tryCatch(chol2inv(chol(XtX + diag(1e-10, k))),
                      error = function(e) ginv_fallback(XtX))
  Xu <- X * u
  meat <- crossprod(Xu)
  if (lag >= 1L && n > lag + 1L) {
    for (l in seq_len(lag)) {
      w <- 1 - l / (lag + 1)
      gamma_l <- crossprod(Xu[(l + 1L):n, , drop = FALSE], Xu[seq_len(n - l), , drop = FALSE])
      meat <- meat + w * (gamma_l + t(gamma_l))
    }
  }
  dof <- max(1L, n - k)
  vcov_hac <- (n / dof) * (XtX_inv %*% meat %*% XtX_inv)
  se <- sqrt(pmax(diag(vcov_hac), 1e-16))
  names(se) <- names(beta)
  t_stat <- beta / se
  p_val <- 2 * stats::pt(-abs(t_stat), df = dof)
  names(t_stat) <- names(p_val) <- names(beta)
  rss <- sum(u^2)
  tss <- sum((y - mean(y))^2)
  r2 <- if (tss > 0) max(0, 1 - rss / tss) else 0
  list(coefficients = beta, se = se, t = t_stat, p = p_val, vcov = vcov_hac,
       residuals = u, fitted = drop(X %*% beta), r2 = r2, n = n, df = dof, ok = ok)
}

# ==== [B4] GARCH(1,1) Y DCC-GARCH (ENGLE, 2002) =======================
# Estimación en dos etapas, como propone Engle (2002):
#   1) un GARCH(1,1) por mercado -> residuos estandarizados z;
#   2) la dinámica de la correlación: Q_t = (1-a-b) Qbar + a z z' + b Q_{t-1}.
# Los parámetros (alpha, beta) y (a, b) se transforman para que sean
# positivos y sumen menos que 1 (estacionariedad).
coefficients_ab <- function(theta) {
  w <- exp(c(0, theta) - max(c(0, theta)))
  0.9995 * w[-1L] / sum(w)
}

garch_variance <- function(e, h0, ab) {
  omega <- (1 - sum(ab)) * h0          # varianza de largo plazo = h0
  step <- omega + ab[1L] * utils::head(e, -1L)^2
  h <- c(h0, as.numeric(stats::filter(step, ab[2L], method = "recursive", init = h0)))
  pmax(h, 1e-10)
}

fit_garch <- function(y) {
  mu <- mean(y)
  h0 <- stats::var(y)
  e <- y - mu
  if (!is.finite(h0) || h0 <= 1e-10) stop("Varianza insuficiente para GARCH.")
  objective <- function(theta) {          # -log verosimilitud normal (sin constantes)
    h <- garch_variance(e, h0, coefficients_ab(theta))
    mean(log(h) + e^2 / h)
  }
  starts <- list(log(c(0.06, 0.88) / 0.06), log(c(0.10, 0.80) / 0.10))
  opts <- lapply(starts, function(st) {
    tryCatch(stats::optim(st, objective, method = "L-BFGS-B",
                          lower = rep(-14, 2L), upper = rep(14, 2L)),
             error = function(err) list(convergence = 1L, value = Inf))
  })
  ok <- vapply(opts, function(z) z$convergence == 0L && is.finite(z$value), logical(1L))
  best <- if (any(ok)) {
    opts[ok][[which.min(vapply(opts[ok], function(z) z$value, numeric(1L)))]]
  } else {
    stats::optim(starts[[1L]], objective, method = "Nelder-Mead")
  }
  ab <- coefficients_ab(best$par)
  list(mu = mu, h0 = h0, ab = ab, h = garch_variance(e, h0, ab))
}

# --- DCC VECTORIZADO --------------------------------------------------
# Antes se recorría día por día con un for (lento). Cada elemento de Q_t
# sigue una recursión lineal propia, así que se calcula para TODOS los
# días de una vez con stats::filter (código en C). La verosimilitud usa
# una descomposición de Cholesky hecha "en paralelo" para todos los días.
# El resultado es el mismo que el del for (verificado en verificacion.R).
dcc_q_series <- function(z, target, ab) {
  n <- nrow(z); k <- ncol(z)
  pairs <- which(upper.tri(diag(k), diag = TRUE), arr.ind = TRUE)
  q <- matrix(NA_real_, n, nrow(pairs))
  c0 <- (1 - sum(ab)) * target
  for (p in seq_len(nrow(pairs))) {
    i <- pairs[p, 1L]; j <- pairs[p, 2L]
    q[1L, p] <- target[i, j]
    if (n > 1L) {
      u <- c0[i, j] + ab[1L] * z[-n, i] * z[-n, j]
      q[-1L, p] <- stats::filter(u, ab[2L], method = "recursive", init = target[i, j])
    }
  }
  list(q = q, pairs = pairs)
}

dcc_correlations <- function(z, target, ab) {
  # Devuelve una matriz n x (k*k) con R_t[i, j] en la columna (j-1)*k + i
  k <- ncol(z)
  qs <- dcc_q_series(z, target, ab)
  diag_col <- vapply(seq_len(k), function(i) which(qs$pairs[, 1L] == i & qs$pairs[, 2L] == i), 1L)
  d <- sqrt(pmax(qs$q[, diag_col, drop = FALSE], 1e-12))
  r <- matrix(0, nrow(z), k * k)
  for (p in seq_len(nrow(qs$pairs))) {
    i <- qs$pairs[p, 1L]; j <- qs$pairs[p, 2L]
    val <- if (i == j) 1 else qs$q[, p] / (d[, i] * d[, j])
    r[, (j - 1L) * k + i] <- val
    r[, (i - 1L) * k + j] <- val
  }
  r
}

dcc_negloglik <- function(z, target, ab) {
  # -log verosimilitud de la etapa 2: mean( log|R_t| + z_t' R_t^-1 z_t )
  k <- ncol(z)
  r <- dcc_correlations(z, target, ab)
  R <- function(i, j) r[, (j - 1L) * k + i]
  L <- vector("list", k * k)                  # Cholesky inferior, por día
  idx <- function(i, j) (j - 1L) * k + i
  logdet <- 0; v <- vector("list", k); quad <- 0
  for (j in seq_len(k)) {
    s <- R(j, j)
    if (j > 1L) for (m in seq_len(j - 1L)) s <- s - L[[idx(j, m)]]^2
    if (any(!is.finite(s)) || any(s <= 1e-12)) return(1e10)   # no definida positiva
    L[[idx(j, j)]] <- sqrt(s)
    if (j < k) for (i in (j + 1L):k) {
      s2 <- R(i, j)
      if (j > 1L) for (m in seq_len(j - 1L)) s2 <- s2 - L[[idx(i, m)]] * L[[idx(j, m)]]
      L[[idx(i, j)]] <- s2 / L[[idx(j, j)]]
    }
    logdet <- logdet + 2 * log(L[[idx(j, j)]])
  }
  for (i in seq_len(k)) {                       # resolver L v = z_t (sustitución)
    s <- z[, i]
    if (i > 1L) for (m in seq_len(i - 1L)) s <- s - L[[idx(i, m)]] * v[[m]]
    v[[i]] <- s / L[[idx(i, i)]]
    quad <- quad + v[[i]]^2
  }
  mean(logdet + quad)
}

fit_dcc <- function(x) {
  fits <- setNames(lapply(seq_len(ncol(x)), function(j) fit_garch(x[, j])), colnames(x))
  mu <- vapply(fits, function(f) f$mu, numeric(1L))
  h <- vapply(fits, function(f) f$h, numeric(nrow(x)))
  z <- sweep(x, 2L, mu, "-") / sqrt(h)
  target <- crossprod(z) / nrow(z) + diag(1e-8, ncol(x))     # Qbar
  objective <- function(theta) dcc_negloglik(z, target, coefficients_ab(theta))
  opts <- lapply(list(c(0.035, 0.94), c(0.12, 0.75)), function(a) {
    tryCatch(stats::optim(log(a / (1 - sum(a))), objective, method = "L-BFGS-B",
                          lower = rep(-14, 2L), upper = rep(14, 2L),
                          control = list(maxit = 180L)),
             error = function(err) list(convergence = 1L, value = Inf))
  })
  ok <- vapply(opts, function(z) z$convergence == 0L && is.finite(z$value), logical(1L))
  best <- if (any(ok)) {
    opts[ok][[which.min(vapply(opts[ok], function(z) z$value, numeric(1L)))]]
  } else {
    stats::optim(log(c(0.035, 0.94) / 0.025), objective, method = "Nelder-Mead")
  }
  list(fits = fits, target = target, ab = coefficients_ab(best$par),
       convergencia = if (any(ok)) 0L else 1L)
}

dcc_path <- function(model, x) {
  e <- sweep(x, 2L, vapply(model$fits, function(z) z$mu, numeric(1L)), "-")
  h <- vapply(seq_len(ncol(x)), function(j) {
    f <- model$fits[[j]]
    garch_variance(e[, j], f$h0, f$ab)
  }, numeric(nrow(x)))
  z <- e / sqrt(h)
  list(h = h, z = z, corr = dcc_correlations(z, model$target, model$ab))
}

# ==== [B5] CORRELACIONES MÓVILES, DCC Y AJUSTE POR FACTORES ===========
pair_indexes <- function(x) utils::combn(ncol(x), 2L)
pair_labels <- function(x) {
  p <- pair_indexes(x)
  apply(p, 2L, function(j) paste(colnames(x)[j], collapse = "__"))
}
pair_values <- function(m, pairs) m[cbind(pairs[1L, ], pairs[2L, ])]

# Residuos de una regresión móvil de cada bolsa contra S&P 500 y dlog(VIX),
# estimada solo con datos PREVIOS a cada día (sin mirar el futuro).
factor_paths <- function(x, f, window) {
  residuals <- x * NA_real_
  design <- cbind(1, f)
  for (i in seq.int(window + 1L, nrow(x))) {
    rows <- seq.int(i - window, i - 1L)
    co <- stats::lm.fit(design[rows, , drop = FALSE], x[rows, , drop = FALSE])$coefficients
    if (anyNA(co)) next
    residuals[i, ] <- x[i, ] - drop(design[i, , drop = FALSE] %*% co)
  }
  residuals
}

correlation_paths <- function(x, dates, model, window) {
  dcc <- dcc_path(model, x)
  k <- ncol(x)
  pairs <- pair_indexes(x)
  labels <- pair_labels(x)
  dynamic <- dcc$corr[, (pairs[2L, ] - 1L) * k + pairs[1L, ], drop = FALSE]
  mobile <- matrix(NA_real_, nrow(x), length(labels))
  if (nrow(x) >= window) {
    for (i in seq.int(window, nrow(x))) {
      mobile[i, ] <- pair_values(stats::cor(x[seq.int(i - window + 1L, i), , drop = FALSE]), pairs)
    }
  }
  colnames(dynamic) <- colnames(mobile) <- labels
  list(dates = dates, dcc = dynamic, mobile = mobile, z = dcc$z, h = dcc$h, corr = dcc$corr)
}

describe_events <- function(paths, events, layer, n_pre, n_crisis) {
  rows <- lapply(seq_len(nrow(events)), function(i) {
    anch <- events$fecha[i]
    if (sum(paths$dates < anch) < n_pre || sum(paths$dates >= anch) < n_crisis) return(NULL)
    w <- event_rows(paths$dates, anch, n_pre, n_crisis)
    b_dcc <- colMeans(paths$dcc[w$pre, , drop = FALSE], na.rm = TRUE)
    a_dcc <- colMeans(paths$dcc[w$crisis, , drop = FALSE], na.rm = TRUE)
    b_mov <- colMeans(paths$mobile[w$pre, , drop = FALSE], na.rm = TRUE)
    a_mov <- colMeans(paths$mobile[w$crisis, , drop = FALSE], na.rm = TRUE)
    data.frame(capa = layer, evento = events$evento[i], par = colnames(paths$dcc),
               dcc_antes = b_dcc, dcc_crisis = a_dcc, cambio_dcc = a_dcc - b_dcc,
               movil_antes = b_mov, movil_crisis = a_mov, cambio_movil = a_mov - b_mov,
               row.names = NULL, stringsAsFactors = FALSE)
  })
  do.call(rbind, Filter(Negate(is.null), rows))
}

# ==== [B5b] REGRESIONES DCC SOBRE CRISIS (CHIANG, JEON Y LI, 2007) =====
# Ecuacion de media (fase 1): rho_t = a + gamma*rho_{t-1} + b*VIX_q90 + sum d_k*D_k + u_t.
# Ecuacion de varianza / herding (fase 2): ln(u_t^2) sobre VIX_q90 y dummies de crisis.
chiang_dcc_regressions <- function(paths_list, vix_dates, vix_vec, events, crisis_len = 30L) {
  results <- list()
  for (layer_name in names(paths_list)) {
    p_obj <- paths_list[[layer_name]]
    dts <- p_obj$dates
    dcc_mat <- cbind(Promedio_Regional = rowMeans(p_obj$dcc), p_obj$dcc)

    dm <- matrix(0, length(dts), nrow(events), dimnames = list(NULL, events$evento))
    for (i in seq_len(nrow(events))) {
      idx <- utils::head(which(dts >= events$fecha[i]), crisis_len)
      if (length(idx)) dm[idx, i] <- 1
    }
    keep_ev <- colSums(dm) >= 10L
    dm <- dm[, keep_ev, drop = FALSE]

    vix_aligned <- vix_vec[match(dts, vix_dates)]
    use_vix <- sum(is.finite(vix_aligned)) >= 30L
    high_vix <- if (use_vix) {
      vix_q90 <- stats::quantile(vix_aligned, 0.90, na.rm = TRUE)
      as.double(is.finite(vix_aligned) & vix_aligned >= vix_q90)
    } else NULL
    if (!is.null(high_vix) && (sum(high_vix) < 5L || all(high_vix == 1))) use_vix <- FALSE

    for (col_j in seq_len(ncol(dcc_mat))) {
      rho_t <- dcc_mat[, col_j]
      n <- length(rho_t)
      X <- cbind(Intercepto = 1, rho_rezago1 = c(NA_real_, rho_t[-n]))
      if (use_vix) X <- cbind(X, VIX_alto_q90 = high_vix)
      if (ncol(dm) > 0L) X <- cbind(X, dm)

      ok <- is.finite(rho_t) & rowSums(!is.finite(X)) == 0L
      if (sum(ok) <= ncol(X) + 5L) next
      fit_mean <- ols_hac(rho_t[ok], X[ok, , drop = FALSE])
      u2_log <- log(pmax(fit_mean$residuals^2, 1e-10))
      X_var <- X[ok, setdiff(colnames(X), "rho_rezago1"), drop = FALSE]
      fit_var <- ols_hac(u2_log, X_var)

      terms_ev <- c(if (use_vix) "VIX_alto_q90", colnames(dm))
      for (tm in terms_ev) {
        pos_m <- match(tm, names(fit_mean$coefficients))
        pos_v <- match(tm, names(fit_var$coefficients))
        results[[length(results) + 1L]] <- data.frame(
          capa = layer_name,
          serie_correlacion = colnames(dcc_mat)[col_j],
          variable_crisis = tm,
          coef_nivel_DCC = fit_mean$coefficients[pos_m],
          se_HAC_nivel = fit_mean$se[pos_m],
          t_HAC_nivel = fit_mean$t[pos_m],
          p_HAC_nivel = fit_mean$p[pos_m],
          persistencia_AR1 = fit_mean$coefficients["rho_rezago1"],
          coef_log_var_DCC = if (!is.na(pos_v)) fit_var$coefficients[pos_v] else NA_real_,
          p_HAC_log_var_DCC = if (!is.na(pos_v)) fit_var$p[pos_v] else NA_real_,
          R2_ecuacion_media = fit_mean$r2,
          row.names = NULL, stringsAsFactors = FALSE
        )
      }
    }
  }
  out <- do.call(rbind, results)
  if (is.null(out) || !nrow(out)) return(out)
  out$p_HAC_nivel_Holm <- stats::p.adjust(out$p_HAC_nivel, "holm")
  out
}

# ==== [B6] CANAL CAMBIARIO (DESCOMPOSICIÓN CONTABLE) ==================
# Identidad exacta: r_usd = r_local + s (s = apreciación de la moneda).
# Cov(usd_i, usd_j) = Cov(l_i, l_j) + Cov(s_i, s_j) + Cov(l_i, s_j) + Cov(s_i, l_j)
# Dividiendo por sd(usd_i) sd(usd_j), los tres aportes SUMAN la correlación
# en USD. Es contable (no causal). Idea: Bekaert, Harvey, Kiguel y Wang (2016)
# separan el comovimiento de acciones y de monedas.
currency_equity_decomposition <- function(dates, usd, local, fx, events, n_pre, n_crisis) {
  pairs <- pair_indexes(usd)
  compute_slice <- function(rows, label) {
    u <- usd[rows, , drop = FALSE]; l <- local[rows, , drop = FALSE]; s <- fx[rows, , drop = FALSE]
    sd_u <- apply(u, 2L, stats::sd)
    cov_u <- stats::cov(u); cov_l <- stats::cov(l); cov_s <- stats::cov(s); cov_ls <- stats::cov(l, s)
    do.call(rbind, lapply(seq_len(ncol(pairs)), function(idx) {
      i <- pairs[1L, idx]; j <- pairs[2L, idx]
      denom <- max(sd_u[i] * sd_u[j], 1e-12)
      corr_usd <- cov_u[i, j] / denom
      comp_eq <- cov_l[i, j] / denom
      comp_fx <- cov_s[i, j] / denom
      comp_cross <- (cov_ls[i, j] + cov_ls[j, i]) / denom
      data.frame(
        regimen = label, par = paste0(colnames(usd)[i], "__", colnames(usd)[j]),
        sesiones = length(rows), corr_usd_total = corr_usd,
        aporte_bolsa_local = comp_eq, aporte_tipo_cambio = comp_fx,
        aporte_cruzado_bolsa_fx = comp_cross,
        suma_aportes_menos_total = comp_eq + comp_fx + comp_cross - corr_usd,  # debe ser 0
        proporcion_canal_cambiario_y_cruzado =
          if (abs(corr_usd) > 0.02) (comp_fx + comp_cross) / corr_usd else NA_real_,
        stringsAsFactors = FALSE)
    }))
  }
  slices <- list(compute_slice(seq_len(nrow(usd)), "Muestra_Completa"))
  for (e_i in seq_len(nrow(events))) {
    w <- event_rows(dates, events$fecha[e_i], n_pre, n_crisis)
    slices[[length(slices) + 1L]] <- compute_slice(w$pre, paste0(events$evento[e_i], "_Pre"))
    slices[[length(slices) + 1L]] <- compute_slice(w$crisis, paste0(events$evento[e_i], "_Crisis"))
  }
  country <- do.call(rbind, lapply(seq_len(ncol(usd)), function(j) {
    v_u <- stats::var(usd[, j]); v_l <- stats::var(local[, j]); v_s <- stats::var(fx[, j])
    c_ls <- 2 * stats::cov(local[, j], fx[, j])
    data.frame(mercado = colnames(usd)[j], var_usd = v_u,
               pct_var_bolsa_local = 100 * v_l / v_u, pct_var_fx = 100 * v_s / v_u,
               pct_var_cruzada = 100 * c_ls / v_u, stringsAsFactors = FALSE)
  }))
  list(pairs = do.call(rbind, slices), countries = country)
}

# ==== [B7] CONTAGIO: FORBES Y RIGOBON (2002) ===========================
# La correlación sube mecánicamente cuando sube la volatilidad del país
# fuente. FR corrigen la correlación de crisis:
#     rho* = rho_c / sqrt(1 + delta (1 - rho_c^2)),  delta = Var_c/Var_pre - 1
# y prueban si rho* > rho_pre.
# TEST PRINCIPAL (analítico, como en FR 2002): transformación z de Fisher,
#     z = (atanh(rho*) - atanh(rho_pre)) / sqrt(1/(n_c-3) + 1/(n_pre-3)),
# unilateral (H1: aumento). No depende de réplicas, así que no tiene "piso".
# ROBUSTEZ: bootstrap por bloques (no asume normalidad).
# Si el origen es "Ambas", se exige significancia con cualquiera de los dos
# mercados como fuente (se toma el mayor valor p: conservador).
# Limitación (Corsetti, Pericoli y Sbracia, 2005): la corrección supone que
# el shock del país fuente explica el alza de varianza; si cambia la varianza
# idiosincrática, FR puede ocultar contagio.
fr_effect <- function(pre, crisis, pairs) {
  # Una sola matriz de covarianza por ventana (de ella salen varianzas y correlaciones)
  C0 <- stats::cov(pre); C1 <- stats::cov(crisis)
  var0 <- diag(C0); var1 <- diag(C1)
  if (any(var0 < 1e-12 | var1 < 1e-12)) return(NULL)
  ia <- pairs[1L, ]; ib <- pairs[2L, ]
  rho0 <- C0[cbind(ia, ib)] / sqrt(var0[ia] * var0[ib])
  rho1 <- C1[cbind(ia, ib)] / sqrt(var1[ia] * var1[ib])
  delta <- var1 / var0 - 1                         # aumento relativo de varianza
  adj_a <- rho1 / sqrt(pmax(1 + delta[ia] * (1 - rho1^2), 1e-8))   # fuente = mercado a
  adj_b <- rho1 / sqrt(pmax(1 + delta[ib] * (1 - rho1^2), 1e-8))   # fuente = mercado b
  rbind(before = rho0, after = rho1, raw = rho1 - rho0,
        fr_a = adj_a - rho0, fr_b = adj_b - rho0,
        delta_a = delta[ia], delta_b = delta[ib])
}

fisher_p <- function(rho_crisis, rho_pre, n_crisis, n_pre) {
  clip <- function(r) pmin(pmax(r, -0.999999), 0.999999)
  z <- (atanh(clip(rho_crisis)) - atanh(clip(rho_pre))) / sqrt(1 / (n_crisis - 3) + 1 / (n_pre - 3))
  stats::pnorm(z, lower.tail = FALSE)
}

block_sample <- function(n, size) {
  starts <- sample.int(n, ceiling(n / size), replace = TRUE)
  utils::head(as.vector(outer(seq_len(size) - 1L, starts - 1L, "+") %% n) + 1L, n)
}

event_seed <- function(base_seed, event, scenario) {
  # Semilla propia por (crisis, escenario): el bootstrap da lo mismo si se
  # corre todo junto (main.R) o una sola crisis (defensa.R).
  key <- utf8ToInt(paste(event, scenario, sep = "|"))
  as.integer((base_seed + sum(key * seq_along(key))) %% .Machine$integer.max)
}

contrast_event <- function(dates, x, f, event, anchor, origin_market, n_pre, n_crisis,
                           block, B, seed, scenario) {
  w <- event_rows(dates, anchor, n_pre, n_crisis)
  values <- x[c(w$pre, w$crisis), , drop = FALSE]
  design <- if (!is.null(f)) cbind(1, f[c(w$pre, w$crisis), , drop = FALSE])
  p <- pair_indexes(x)
  base_rows <- seq_len(n_pre); crisis_rows <- n_pre + seq_len(n_crisis)
  compare <- function(idx_pre, idx_crisis) {
    ids <- c(idx_pre, n_pre + idx_crisis)
    z <- values[ids, , drop = FALSE]
    if (!is.null(design)) {
      # Exposicion a S&P 500 y VIX estimada SOLO con la ventana previa
      f2 <- design[ids, , drop = FALSE]
      fit <- .lm.fit(f2[base_rows, , drop = FALSE], z[base_rows, , drop = FALSE])
      if (fit$rank < ncol(f2)) return(NULL)
      co <- fit$coefficients
      if (isTRUE(fit$pivoted)) co <- co[order(fit$pivot), , drop = FALSE]
      z <- z - f2 %*% co
    }
    fr_effect(z[base_rows, , drop = FALSE], z[crisis_rows, , drop = FALSE], p)
  }
  obs <- compare(base_rows, seq_len(n_crisis))
  if (is.null(obs)) stop("Varianza insuficiente en el episodio ", event)

  a <- colnames(x)[p[1L, ]]; b <- colnames(x)[p[2L, ]]
  orig_a <- origin_market != "Ambas" & a == origin_market
  orig_b <- origin_market != "Ambas" & b == origin_market
  pick <- function(pa, pb) ifelse(orig_a, pa, ifelse(orig_b, pb, pmax(pa, pb)))

  # --- Test analítico (principal) ---
  rho0 <- obs["before", ]
  p_raw_an <- fisher_p(obs["after", ], rho0, n_crisis, n_pre)
  p_fra_an <- fisher_p(rho0 + obs["fr_a", ], rho0, n_crisis, n_pre)
  p_frb_an <- fisher_p(rho0 + obs["fr_b", ], rho0, n_crisis, n_pre)
  p_fr_an <- pick(p_fra_an, p_frb_an)
  cambio_fr <- ifelse(orig_a, obs["fr_a", ], ifelse(orig_b, obs["fr_b", ],
                      ifelse(p_fra_an >= p_frb_an, obs["fr_a", ], obs["fr_b", ])))

  # --- Bootstrap por bloques (robustez) ---
  p_boot_raw <- p_boot_fr <- rep(NA_real_, ncol(p)); complete <- 0L
  if (B > 0L) {
    set.seed(event_seed(seed, event, scenario))
    est <- obs[c("raw", "fr_a", "fr_b"), , drop = FALSE]
    exceed <- est * 0; attempts <- 0L
    max_attempts <- B + max(250L, ceiling(B / 4))
    while (complete < B && attempts < max_attempts) {
      attempts <- attempts + 1L
      rep_ <- compare(block_sample(n_pre, block), block_sample(n_crisis, block))
      if (is.null(rep_)) next
      # p = proporción de réplicas centradas en el estimado que lo igualan o superan
      exceed <- exceed + (rep_[rownames(est), , drop = FALSE] - est >= est)
      complete <- complete + 1L
    }
    if (complete < max(20L, floor(0.8 * B))) stop("Remuestreo insuficiente en ", event)
    probs <- (1 + exceed) / (complete + 1)
    p_boot_raw <- probs["raw", ]
    p_boot_fr <- pick(probs["fr_a", ], probs["fr_b", ])
  }

  data.frame(
    evento = event, mercado_a = a, mercado_b = b, fuente = ifelse(orig_a | orig_b, origin_market, "Ambas"),
    antes_desde = min(dates[w$pre]), antes_hasta = max(dates[w$pre]),
    crisis_desde = min(dates[w$crisis]), crisis_hasta = max(dates[w$crisis]),
    n_antes = n_pre, n_crisis = n_crisis,
    r_antes = rho0, r_crisis = obs["after", ], cambio_bruto = obs["raw", ],
    cambio_FR = cambio_fr, cambio_var_a = obs["delta_a", ], cambio_var_b = obs["delta_b", ],
    alerta_var_cae = (obs["delta_a", ] < 0) | (obs["delta_b", ] < 0),
    p_bruto = p_raw_an, p_FR = p_fr_an,
    p_bruto_bootstrap = p_boot_raw, p_FR_bootstrap = p_boot_fr,
    replicas_validas = complete, row.names = NULL, stringsAsFactors = FALSE)
}

weekly_panel <- function(dates, x, f) {
  # Suma de retornos logarítmicos por semana (lunes a viernes)
  monday <- dates - (as.POSIXlt(dates)$wday + 6L) %% 7L
  agg <- rowsum(cbind(x, f), as.character(monday), reorder = TRUE)
  k <- ncol(x)
  list(dates = as.Date(rownames(agg)), x = agg[, seq_len(k), drop = FALSE],
       f = agg[, k + seq_len(ncol(f)), drop = FALSE])
}

contrast_scenario <- function(name, dates, x, f, events, n_pre, n_crisis, block, B, seed,
                              alfa, weekly = FALSE) {
  rows <- lapply(seq_len(nrow(events)), function(i) {
    anch <- events$fecha[i]
    # En frecuencia semanal, monday puede preceder a eventos a mitad de semana:
    # excluir la semana parcial que contiene el ancla para no contaminar la ventana pre.
    keep <- !weekly | (dates >= anch) | (dates + 6L < anch)
    d_sub <- dates[keep]
    if (sum(d_sub < anch) < n_pre || sum(d_sub >= anch) < n_crisis) return(NULL)
    f_sub <- if (!is.null(f)) f[keep, , drop = FALSE] else NULL
    contrast_event(d_sub, x[keep, , drop = FALSE], f_sub, events$evento[i], anch,
                   events$mercado_origen[i], n_pre, n_crisis, block, B, seed, name)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(NULL)
  all <- do.call(rbind, rows)
  all$escenario <- name
  # Holm sobre TODAS las pruebas del escenario (crisis x pares): estricto
  all$p_FR_Holm_escenario <- stats::p.adjust(all$p_FR, "holm")
  # Holm dentro de cada crisis (10 pares): es el que reproduce defensa.R
  all$p_FR_Holm_crisis <- stats::ave(all$p_FR, all$evento, FUN = function(v) stats::p.adjust(v, "holm"))
  all$significativo_FR_Holm_escenario <- all$p_FR_Holm_escenario < alfa
  all
}

summarise_fr <- function(fr, alfa) {
  do.call(rbind, lapply(split(fr, list(fr$escenario, fr$evento), drop = TRUE), function(z) {
    data.frame(escenario = z$escenario[1L], evento = z$evento[1L], pares = nrow(z),
               cambio_bruto_promedio = mean(z$cambio_bruto),
               cambio_FR_promedio = mean(z$cambio_FR),
               pares_p_FR_bajo_alfa = sum(z$p_FR < alfa),
               pares_FR_Holm_escenario = sum(z$p_FR_Holm_escenario < alfa),
               pares_FR_Holm_crisis = sum(z$p_FR_Holm_crisis < alfa),
               pares_FR_bootstrap_bajo_alfa = sum(z$p_FR_bootstrap < alfa),
               minimo_p_FR = min(z$p_FR), minimo_p_FR_Holm_escenario = min(z$p_FR_Holm_escenario),
               minimo_p_FR_bootstrap = min(z$p_FR_bootstrap),
               row.names = NULL, stringsAsFactors = FALSE)
  }))
}

# ==== [B7b] CONTAGIO CORSETTI, PERICOLI Y SBRACIA (2005) ================
# Corrige el sesgo a la baja de FR cuando el pais fuente tiene ruido
# idiosincratico (lambda_j = Var(idiosincratica)/Var(sistematica) > 0).
# Con lambda_0 = lambda_1 = 0 se reduce exactamente al umbral de FR (2002).
cps_benchmark_corr <- function(rho0, delta_j, lam0_j, lam1_j) {
  max_lam0 <- pmax(0, 1 / pmax(rho0^2, 1e-4) - 1 - 1e-6)
  lam0_adm <- pmin(pmax(lam0_j, 0), max_lam0)
  lam1_adm <- pmax(lam1_j, 0)
  psi <- (1 + lam0_adm) / (1 + lam1_adm)
  num <- psi^2 * pmax(1 + delta_j, 1e-8)
  den <- 1 + (rho0^2) * ((1 + delta_j) * psi - 1) * (1 + lam0_adm)
  phi <- rho0 * sqrt(pmax(num / pmax(den, 1e-8), 0))
  pmin(pmax(phi, -0.9999), 0.9999)
}

cps_effect <- function(pre_r, cri_r, pre_f, cri_f, pairs) {
  C0 <- stats::cov(pre_r); C1 <- stats::cov(cri_r)
  var0 <- diag(C0); var1 <- diag(C1)
  if (any(var0 < 1e-12 | var1 < 1e-12)) return(NULL)
  ia <- pairs[1L, ]; ib <- pairs[2L, ]
  rho0 <- C0[cbind(ia, ib)] / sqrt(var0[ia] * var0[ib])
  rho1 <- C1[cbind(ia, ib)] / sqrt(var1[ia] * var1[ib])
  delta <- var1 / var0 - 1

  if (!is.null(pre_f) && !is.null(cri_f)) {
    X0 <- cbind(1, pre_f); X1 <- cbind(1, cri_f)
  } else {
    eig0 <- eigen(C0, symmetric = TRUE)
    w_pc1 <- eig0$vectors[, 1L]
    X0 <- cbind(1, as.double(pre_r %*% w_pc1))
    X1 <- cbind(1, as.double(cri_r %*% w_pc1))
  }
  fit0 <- stats::lm.fit(X0, pre_r)
  B0 <- fit0$coefficients
  B0[!is.finite(B0)] <- 0
  sys0 <- X0 %*% B0; sys1 <- X1 %*% B0
  v_sys0 <- pmax(apply(sys0, 2L, stats::var), 1e-8 * var0)
  v_sys1 <- pmax(apply(sys1, 2L, stats::var), 1e-8 * var1)
  v_res0 <- pmax(apply(pre_r - sys0, 2L, stats::var), 1e-8 * var0)
  v_res1 <- pmax(apply(cri_r - sys1, 2L, stats::var), 1e-8 * var1)
  lam0 <- pmin(v_res0 / v_sys0, 250)
  lam1 <- pmin(v_res1 / v_sys1, 250)

  phi_a <- cps_benchmark_corr(rho0, delta[ia], lam0[ia], lam1[ia])
  phi_b <- cps_benchmark_corr(rho0, delta[ib], lam0[ib], lam1[ib])
  phi_const_a <- cps_benchmark_corr(rho0, delta[ia], lam0[ia], lam0[ia])
  phi_const_b <- cps_benchmark_corr(rho0, delta[ib], lam0[ib], lam0[ib])

  rbind(
    rho_antes = rho0, rho_crisis = rho1,
    phi_cps_a = phi_a, phi_cps_b = phi_b,
    exceso_cps_a = rho1 - phi_a, exceso_cps_b = rho1 - phi_b,
    exceso_cps_lam_fijo_a = rho1 - phi_const_a,
    exceso_cps_lam_fijo_b = rho1 - phi_const_b,
    lambda_antes_a = lam0[ia], lambda_crisis_a = lam1[ia],
    lambda_antes_b = lam0[ib], lambda_crisis_b = lam1[ib],
    delta_a = delta[ia], delta_b = delta[ib]
  )
}

contrast_cps_scenario <- function(dates, x, f, events, n_pre, n_crisis, alpha) {
  p <- pair_indexes(x)
  a <- colnames(x)[p[1L, ]]; b <- colnames(x)[p[2L, ]]
  rows <- lapply(seq_len(nrow(events)), function(i) {
    anch <- events$fecha[i]
    if (sum(dates < anch) < n_pre || sum(dates >= anch) < n_crisis) return(NULL)
    w <- event_rows(dates, anch, n_pre, n_crisis)
    pre_f <- if (!is.null(f)) f[w$pre, , drop = FALSE] else NULL
    cri_f <- if (!is.null(f)) f[w$crisis, , drop = FALSE] else NULL
    obs <- cps_effect(x[w$pre, , drop = FALSE], x[w$crisis, , drop = FALSE], pre_f, cri_f, p)
    if (is.null(obs)) return(NULL)
    origin_market <- events$mercado_origen[i]
    orig_a <- origin_market != "Ambas" & a == origin_market
    orig_b <- origin_market != "Ambas" & b == origin_market
    pick <- function(pa, pb) ifelse(orig_a, pa, ifelse(orig_b, pb, pmax(pa, pb)))

    p_a <- fisher_p(obs["rho_crisis", ], obs["phi_cps_a", ], n_crisis, n_pre)
    p_b <- fisher_p(obs["rho_crisis", ], obs["phi_cps_b", ], n_crisis, n_pre)
    p_cps <- pick(p_a, p_b)
    phi_cps <- ifelse(orig_a, obs["phi_cps_a", ], ifelse(orig_b, obs["phi_cps_b", ],
                      ifelse(p_a >= p_b, obs["phi_cps_a", ], obs["phi_cps_b", ])))
    exceso_lam_fijo <- ifelse(orig_a, obs["exceso_cps_lam_fijo_a", ],
                       ifelse(orig_b, obs["exceso_cps_lam_fijo_b", ],
                       ifelse(p_a >= p_b, obs["exceso_cps_lam_fijo_a", ], obs["exceso_cps_lam_fijo_b", ])))
    data.frame(
      evento = events$evento[i], mercado_a = a, mercado_b = b,
      fuente = ifelse(orig_a | orig_b, origin_market, "Ambas"),
      r_antes = obs["rho_antes", ], r_crisis = obs["rho_crisis", ],
      phi_CPS = phi_cps, exceso_CPS = obs["rho_crisis", ] - phi_cps,
      exceso_CPS_lambda_fijo = exceso_lam_fijo,
      lambda_antes_a = obs["lambda_antes_a", ], lambda_crisis_a = obs["lambda_crisis_a", ],
      lambda_antes_b = obs["lambda_antes_b", ], lambda_crisis_b = obs["lambda_crisis_b", ],
      p_CPS = p_cps, row.names = NULL, stringsAsFactors = FALSE
    )
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(list(detail = NULL, summary = NULL))
  detail <- do.call(rbind, rows)
  detail$p_CPS_Holm_escenario <- stats::p.adjust(detail$p_CPS, "holm")
  detail$p_CPS_Holm_crisis <- stats::ave(detail$p_CPS, detail$evento,
                                         FUN = function(v) stats::p.adjust(v, "holm"))
  detail$significativo_CPS_Holm_escenario <- detail$p_CPS_Holm_escenario < alpha

  summary <- do.call(rbind, lapply(split(detail, detail$evento), function(z) {
    data.frame(evento = z$evento[1L], pares = nrow(z),
               exceso_CPS_promedio = mean(z$exceso_CPS),
               pares_p_CPS_bajo_alfa = sum(z$p_CPS < alpha),
               pares_CPS_Holm_crisis = sum(z$p_CPS_Holm_crisis < alpha),
               pares_CPS_Holm_escenario = sum(z$p_CPS_Holm_escenario < alpha),
               minimo_p_CPS = min(z$p_CPS),
               row.names = NULL, stringsAsFactors = FALSE)
  }))
  summary <- summary[match(unique(detail$evento), summary$evento), , drop = FALSE]
  rownames(summary) <- NULL
  list(detail = detail, summary = summary)
}

# ==== [B7c] MODELO MULTIFACTORIAL (BEKAERT ET AL., 2014 Y 2016) =========
# Bekaert, Ehrmann, Fratzscher y Mehl (2014): 3 factores ortogonalizados
# (SP500, VIX_ort, Regional leave-one-out) interactuados con crisis + test Wald
# y descomposicion de varianza (VR).
# Bekaert, Harvey, Kiguel y Wang (2016): dispersion transversal CS_t en crisis.
bekaert_factor_contagion <- function(dates, usd, f, vix_vec, events, crisis_len = 60L) {
  if (is.null(f) || !all(c("SP500", "dlogVIX") %in% colnames(f))) return(NULL)
  n <- nrow(usd); k <- ncol(usd)
  f_us <- as.double(f[, "SP500"])
  fit_vix <- stats::lm.fit(cbind(1, f_us), f[, "dlogVIX"])
  b_vix <- fit_vix$coefficients; b_vix[!is.finite(b_vix)] <- 0
  f_glob_risk <- as.double(f[, "dlogVIX"] - drop(cbind(1, f_us) %*% b_vix))

  cr_pooled <- numeric(n)
  for (i in seq_len(nrow(events))) {
    idx <- utils::head(which(dates >= events$fecha[i]), crisis_len)
    if (length(idx)) cr_pooled[idx] <- 1
  }
  ev_vecs <- stats::setNames(lapply(seq_len(nrow(events)), function(i) {
    d_vec <- numeric(n)
    idx <- utils::head(which(dates >= events$fecha[i]), crisis_len)
    if (length(idx)) d_vec[idx] <- 1
    d_vec
  }), events$evento)
  regimes <- c(list(Crisis_Agrupadas = cr_pooled), ev_vecs)

  rows <- list()
  for (reg_name in names(regimes)) {
    D <- regimes[[reg_name]]
    if (sum(D == 1) < 15L) next
    for (j in seq_len(k)) {
      reg_raw <- rowMeans(usd[, -j, drop = FALSE])
      X_reg <- cbind(1, f_us, f_glob_risk)
      fit_r <- stats::lm.fit(X_reg, reg_raw)
      b_r <- fit_r$coefficients; b_r[!is.finite(b_r)] <- 0
      f_reg <- as.double(reg_raw - drop(X_reg %*% b_r))

      X <- cbind(
        Intercepto = 1,
        Severidad_Crisis_eta = D,
        beta_US = f_us,
        beta_RiesgoGlobal_VIX = f_glob_risk,
        beta_Regional_LOO = f_reg,
        gamma_Contagio_US = f_us * D,
        gamma_Contagio_VIX = f_glob_risk * D,
        gamma_Contagio_Regional = f_reg * D
      )
      fit <- ols_hac(usd[, j], X)
      c_idx <- which(D == 1)
      y_c <- usd[c_idx, j]
      b <- fit$coefficients
      interdep_c <- b["beta_US"] * f_us[c_idx] +
                    b["beta_RiesgoGlobal_VIX"] * f_glob_risk[c_idx] +
                    b["beta_Regional_LOO"] * f_reg[c_idx]
      contag_c <- b["gamma_Contagio_US"] * f_us[c_idx] +
                  b["gamma_Contagio_VIX"] * f_glob_risk[c_idx] +
                  b["gamma_Contagio_Regional"] * f_reg[c_idx]
      var_yc <- max(stats::var(y_c), 1e-12)

      g_idx <- c(6L, 7L, 8L)
      g_vec <- b[g_idx]
      V_g <- fit$vcov[g_idx, g_idx, drop = FALSE]
      wald_stat <- tryCatch(drop(crossprod(g_vec, solve(V_g, g_vec))), error = function(e) NA_real_)
      if (!is.finite(wald_stat) || wald_stat < 0) wald_stat <- NA_real_
      wald_p <- if (is.finite(wald_stat)) stats::pchisq(wald_stat, df = 3L, lower.tail = FALSE) else NA_real_

      rows[[length(rows) + 1L]] <- data.frame(
        definicion_crisis = reg_name,
        mercado = colnames(usd)[j],
        sesiones_crisis = length(c_idx),
        eta_crisis = b["Severidad_Crisis_eta"],
        p_eta_crisis = fit$p["Severidad_Crisis_eta"],
        beta_US = b["beta_US"],
        beta_VIX_ort = b["beta_RiesgoGlobal_VIX"],
        beta_Regional_LOO = b["beta_Regional_LOO"],
        gamma_Contagio_US = b["gamma_Contagio_US"],
        p_gamma_US = fit$p["gamma_Contagio_US"],
        gamma_Contagio_VIX = b["gamma_Contagio_VIX"],
        p_gamma_VIX = fit$p["gamma_Contagio_VIX"],
        gamma_Contagio_Regional = b["gamma_Contagio_Regional"],
        p_gamma_Regional = fit$p["gamma_Contagio_Regional"],
        Wald_Contagio_Conjunto = wald_stat,
        p_Wald_Contagio = wald_p,
        VR_interdependencia_crisis_pct = 100 * stats::var(interdep_c) / var_yc,
        VR_contagio_betas_crisis_pct = 100 * (stats::var(contag_c) + 2 * stats::cov(interdep_c, contag_c)) / var_yc,
        VR_idiosincratica_crisis_pct = 100 * stats::var(fit$residuals[c_idx]) / var_yc,
        R2 = fit$r2, row.names = NULL, stringsAsFactors = FALSE
      )
    }
  }

  r_bar <- rowMeans(usd)
  cs_disp <- sqrt(rowMeans((usd - r_bar)^2))
  X_cs <- cbind(Intercepto = 1, CS_rezago1 = c(NA_real_, cs_disp[-n]), abs_SP500 = abs(f_us))
  if (length(vix_vec) == n && sum(is.finite(vix_vec)) >= 30L &&
      is.finite(stats::sd(vix_vec, na.rm = TRUE)) && stats::sd(vix_vec, na.rm = TRUE) > 1e-12) {
    X_cs <- cbind(X_cs, VIX_nivel = as.double(vix_vec))
  }
  X_cs <- cbind(X_cs, Crisis_Agrupadas = cr_pooled)
  fit_cs <- ols_hac(cs_disp, X_cs)
  cs_summary <- data.frame(
    termino = names(fit_cs$coefficients),
    coeficiente = unname(fit_cs$coefficients),
    se_HAC = unname(fit_cs$se),
    t_HAC = unname(fit_cs$t),
    p_HAC = unname(fit_cs$p),
    R2 = fit_cs$r2,
    row.names = NULL, stringsAsFactors = FALSE
  )
  list(factor_models = do.call(rbind, rows), dispersion = cs_summary)
}

# ==== [B8] COLAS: LONGIN Y SOLNIK (2001); BAE, KAROLYI Y STULZ (2003) ===
# Correlación de excedencia (Longin y Solnik, 2001): correlación entre dos
# mercados usando solo los días en que AMBOS caen más de theta desviaciones
# (cola negativa) o suben más de theta (cola positiva). Se compara con lo
# que daría una normal bivariada con la misma correlación (benchmark
# simulado): bajo normalidad la correlación de excedencia es simétrica y
# baja al alejarse de la media.
exceedance_correlations <- function(x, thresholds, n_sim, seed) {
  zs <- scale(x)
  p <- pair_indexes(x); labels <- pair_labels(x)
  set.seed(seed)
  e1 <- stats::rnorm(n_sim); e2 <- stats::rnorm(n_sim)      # mismos sorteos para todos los pares
  cond_cor <- function(u, v, keep, min_obs = 20L) {
    if (sum(keep) < min_obs) return(c(NA_real_, sum(keep)))
    c(stats::cor(u[keep], v[keep]), sum(keep))
  }
  do.call(rbind, lapply(seq_len(ncol(p)), function(k) {
    u <- zs[, p[1L, k]]; v <- zs[, p[2L, k]]
    rho <- stats::cor(u, v)
    s2 <- rho * e1 + sqrt(pmax(1 - rho^2, 0)) * e2
    do.call(rbind, lapply(thresholds, function(th) {
      neg <- cond_cor(u, v, u < -th & v < -th)
      pos <- cond_cor(u, v, u > th & v > th)
      nor <- cond_cor(e1, s2, e1 < -th & s2 < -th)
      data.frame(par = labels[k], umbral_sd = th, corr_total = rho,
                 corr_cola_negativa = neg[1L], dias_cola_negativa = neg[2L],
                 corr_cola_positiva = pos[1L], dias_cola_positiva = pos[2L],
                 corr_normal_benchmark = nor[1L],
                 asimetria_neg_menos_pos = neg[1L] - pos[1L],
                 exceso_neg_sobre_normal = neg[1L] - nor[1L],
                 stringsAsFactors = FALSE)
    }))
  }))
}

# Coexcedencias (Bae, Karolyi y Stulz, 2003): número de mercados que el
# mismo día están en su 5 % peor (o mejor). Contagio = muchas caídas
# extremas simultáneas. Aquí solo se cuentan (sin su logit multinomial).
coexceedances <- function(x, dates, events, q, n_crisis) {
  low <- sweep(x, 2L, apply(x, 2L, stats::quantile, probs = q), "<")
  high <- sweep(x, 2L, apply(x, 2L, stats::quantile, probs = 1 - q), ">")
  in_crisis <- rep(FALSE, nrow(x))
  for (i in seq_len(nrow(events))) {
    a <- events$fecha[i]
    in_crisis[utils::head(which(dates >= a), n_crisis)] <- TRUE
  }
  k <- ncol(x)
  tab <- function(cnt, mask, label) {
    freq <- tabulate(cnt[mask] + 1L, nbins = k + 1L)
    denom <- max(sum(mask), 1L)
    data.frame(muestra = label, n_mercados_en_cola = 0:k, dias = freq,
               pct_dias = 100 * freq / denom, stringsAsFactors = FALSE)
  }
  n_low <- rowSums(low); n_high <- rowSums(high)
  counts <- rbind(
    cbind(cola = "Negativa", tab(n_low, rep(TRUE, nrow(x)), "Completa")),
    cbind(cola = "Negativa", tab(n_low, in_crisis, "Crisis")),
    cbind(cola = "Negativa", tab(n_low, !in_crisis, "Fuera_de_crisis")),
    cbind(cola = "Positiva", tab(n_high, rep(TRUE, nrow(x)), "Completa")),
    cbind(cola = "Positiva", tab(n_high, in_crisis, "Crisis")),
    cbind(cola = "Positiva", tab(n_high, !in_crisis, "Fuera_de_crisis")))
  summ <- do.call(rbind, lapply(list(list("Negativa", n_low), list("Positiva", n_high)), function(z) {
    cnt <- z[[2L]]
    do.call(rbind, lapply(list(list("Completa", rep(TRUE, nrow(x))), list("Crisis", in_crisis),
                               list("Fuera_de_crisis", !in_crisis)), function(m) {
      c2 <- cnt[m[[2L]]]
      data.frame(cola = z[[1L]], muestra = m[[1L]], dias = length(c2),
                 pct_dias_2_o_mas = 100 * mean(c2 >= 2L),
                 prob_2_o_mas_dado_1_o_mas = if (any(c2 >= 1L)) mean(c2[c2 >= 1L] >= 2L) else NA_real_,
                 stringsAsFactors = FALSE)
    }))
  }))
  list(counts = counts, summary = summ)
}

# ==== [B9] SPILLOVERS: DIEBOLD Y YILMAZ (2012) =========================
# VAR(p) de los retornos; descomposición de varianza GENERALIZADA
# (Pesaran-Shin, no depende del orden de las variables). El índice total =
# % de la varianza de pronóstico que viene de OTROS mercados.
# Gamba-Santamaría et al. (2017) calculan índices de este tipo para
# América Latina (sirve para comparar en el informe).
var_gfevd <- function(x, p, H) {
  n <- nrow(x); k <- ncol(x)
  Y <- x[(p + 1L):n, , drop = FALSE]
  X <- do.call(cbind, c(list(1), lapply(seq_len(p), function(l) x[(p + 1L - l):(n - l), , drop = FALSE])))
  fit <- stats::lm.fit(X, Y)
  B <- fit$coefficients
  B[!is.finite(B)] <- 0
  sigma <- crossprod(fit$residuals) / max(nrow(Y) - ncol(X), 1L)
  A <- lapply(seq_len(p), function(l) t(B[1L + (l - 1L) * k + seq_len(k), , drop = FALSE]))
  Psi <- vector("list", H); Psi[[1L]] <- diag(k)           # coeficientes MA
  if (H > 1L) for (h in 2:H) {
    acc <- matrix(0, k, k)
    for (l in seq_len(min(p, h - 1L))) acc <- acc + A[[l]] %*% Psi[[h - l]]
    Psi[[h]] <- acc
  }
  num <- matrix(0, k, k); den <- rep(0, k)
  for (h in seq_len(H)) {
    PS <- Psi[[h]] %*% sigma
    num <- num + PS^2
    den <- den + rowSums(PS * Psi[[h]])
  }
  theta <- sweep(num, 2L, pmax(diag(sigma), 1e-12), "/") / pmax(den, 1e-12)
  theta <- sweep(theta, 1L, pmax(rowSums(theta), 1e-12), "/")  # normalizar filas a 1
  dimnames(theta) <- list(colnames(x), colnames(x))
  off <- theta; diag(off) <- 0
  list(theta = theta, total = 100 * sum(off) / k,
       desde_otros = 100 * rowSums(off), hacia_otros = 100 * colSums(off))
}

spillover_analysis <- function(x, dates, p, H, window, step) {
  full <- var_gfevd(x, p, H)
  window <- min(window, nrow(x))
  ends <- seq.int(window, nrow(x), by = step)
  rolling <- data.frame(fecha = dates[ends], spillover_total = vapply(ends, function(e) {
    var_gfevd(x[seq.int(e - window + 1L, e), , drop = FALSE], p, H)$total
  }, numeric(1L)))
  table <- data.frame(mercado = colnames(x), round(full$theta * 100, 6),
                      desde_otros = full$desde_otros, hacia_otros = full$hacia_otros,
                      neto = full$hacia_otros - full$desde_otros, check.names = FALSE)
  list(total = full$total, table = table, rolling = rolling)
}

# ==== [B10] CARTERAS FUERA DE MUESTRA (DeMIGUEL ET AL., 2009) =========
# Mínima varianza sin ventas cortas, rebalanceo mensual, costo sobre la
# rotación. Benchmark: 1/N (DeMiguel et al., 2009).
min_variance <- function(sigma, supports = NULL, lower_bound = 0) {
  # Solución exacta para k <= 10: prueba todos los soportes activos (KKT)
  k <- nrow(sigma)
  sigma <- (sigma + t(sigma)) / 2 + diag(1e-8, k)
  if (lower_bound < 0 || lower_bound * k >= 1 - 1e-6) stop("Cota inferior inviable.")
  rem <- 1 - k * lower_bound
  A <- rem^2 * sigma
  b <- rem * lower_bound * as.double(sigma %*% rep(1, k))
  if (!is.null(supports) && k <= 10L) {
    best <- Inf; answer <- NULL
    for (active in supports) {
      m <- length(active)
      inv1 <- tryCatch(solve(A[active, active, drop = FALSE], rep(1, m)), error = function(e) NULL)
      invb <- tryCatch(solve(A[active, active, drop = FALSE], b[active]), error = function(e) NULL)
      if (is.null(inv1) || is.null(invb)) next
      den <- sum(inv1)
      if (!is.finite(den) || den <= 1e-12) next
      v_sub <- ((1 + sum(invb)) / den) * inv1 - invb
      if (any(!is.finite(v_sub)) || any(v_sub < -1e-9)) next
      v <- numeric(k); v[active] <- pmax(v_sub, 0); v <- v / sum(v)
      w <- lower_bound + rem * v
      risk <- drop(crossprod(w, sigma %*% w))
      if (risk < best) { best <- risk; answer <- w }
    }
    if (!is.null(answer)) return(answer)
  }
  # Respaldo escalable Frank-Wolfe para k > 10
  v <- rep(1 / k, k)
  for (iter in seq_len(400L)) {
    grad <- as.double(A %*% v + b)
    j_min <- which.min(grad)
    s <- numeric(k); s[j_min] <- 1
    d <- s - v
    denom_q <- drop(crossprod(d, A %*% d))
    step <- if (denom_q > 1e-12) min(max(-sum(grad * d) / denom_q, 0), 1) else (2 / (iter + 2))
    if (step < 1e-9) break
    v <- v + step * d
  }
  w <- lower_bound + rem * (v / sum(v))
  w / sum(w)
}

factor_covariance_bhz <- function(x_win, f_win) {
  # Bekaert, Hodrick y Zhang (2009): factores globales + factor regional
  reg <- rowMeans(x_win)
  reg_orth <- stats::lm.fit(cbind(1, f_win), reg)$residuals
  F_all <- cbind(f_win, Reg = reg_orth)
  design <- cbind(1, F_all)
  fit <- stats::lm.fit(design, x_win)
  if (fit$rank < ncol(design) || anyNA(fit$coefficients)) return(NULL)
  B <- t(fit$coefficients[-1L, , drop = FALSE])
  B %*% stats::cov(F_all) %*% t(B) + diag(pmax(apply(fit$residuals, 2L, stats::var), 1e-6), ncol(x_win))
}

portfolio_backtest <- function(x, dates, local_x, factors, train_n, cov_window, bps) {
  if (nrow(x) <= train_n + 30L) stop("Muestra muy corta para la ventana de entrenamiento de carteras.")
  k <- ncol(x)
  supports <- if (k <= 10L) do.call(c, lapply(seq_len(k), function(m) utils::combn(k, m, simplify = FALSE))) else NULL
  training <- x[seq_len(train_n), , drop = FALSE]
  model <- fit_dcc(training)                 # DCC estimado solo con el entrenamiento
  path <- dcc_path(model, x)                 # luego filtrado hacia adelante (sin look-ahead)
  observed <- expm1(x / 100)
  static <- min_variance(stats::cov(training), supports)
  strategies <- c("Estatica", "DCC", "Historica_movil", "MinVar_Restringida_1_2N",
                  "Factor_Global_Regional", "MinVar_pesos_moneda_local", "Equiponderada")
  oos <- seq.int(train_n + 1L, nrow(x))
  rebalance <- !duplicated(format(dates[oos], "%Y-%m"))
  gross <- net <- turnover <- matrix(0, length(oos), length(strategies), dimnames = list(NULL, strategies))
  allocations <- list(); holdings <- NULL
  for (i in seq_along(oos)) {
    t <- oos[i]
    if (rebalance[i]) {
      window <- seq.int(t - min(cov_window, t - 1L), t - 1L)          # solo datos previos a t
      cov_hist <- stats::cov(x[window, , drop = FALSE])
      R_t <- matrix(path$corr[t, ], k, k)
      sigma_dcc <- R_t * tcrossprod(sqrt(path$h[t, ]))
      f_win <- factors[window, , drop = FALSE]; ok_f <- stats::complete.cases(f_win)
      sigma_fac <- if (sum(ok_f) >= 60L) {
        factor_covariance_bhz(x[window[ok_f], , drop = FALSE], f_win[ok_f, , drop = FALSE])
      } else NULL
      w_factor <- if (!is.null(sigma_fac)) min_variance(sigma_fac, supports) else min_variance(cov_hist, supports)
      weights <- cbind(static, min_variance(sigma_dcc, supports), min_variance(cov_hist, supports),
                       min_variance(cov_hist, supports, lower_bound = 1 / (2 * k)), w_factor,
                       min_variance(stats::cov(local_x[window, , drop = FALSE]), supports),
                       rep(1 / k, k))
      colnames(weights) <- strategies
      stopifnot(all(weights >= -1e-10), all(abs(colSums(weights) - 1) < 1e-8))
      turnover[i, ] <- if (i == 1L) 1 else colSums(abs(weights - holdings)) / 2
      holdings <- weights
      allocations[[length(allocations) + 1L]] <- data.frame(
        fecha = dates[t], estrategia = rep(strategies, each = k),
        mercado = rep(colnames(x), length(strategies)), peso = as.vector(weights))
    }
    realized <- observed[t, ]
    gross[i, ] <- drop(crossprod(realized, holdings))
    net[i, ] <- (1 - turnover[i, ] * bps / 10000) * (1 + gross[i, ]) - 1
    holdings <- sweep(holdings * (1 + realized), 2L, 1 + gross[i, ], "/")   # deriva de pesos
  }
  # Cobertura cambiaria teórica (Ang y Bekaert, 2002): retornos locales,
  # sin costo de forwards; es una cota, no una estrategia implementable.
  obs_loc <- expm1(local_x / 100); h_loc <- rep(1 / k, k)
  net_loc <- turn_loc <- numeric(length(oos))
  for (i in seq_along(oos)) {
    t <- oos[i]
    turn <- 0
    if (rebalance[i]) {
      w_l <- min_variance(stats::cov(local_x[seq.int(t - min(cov_window, t - 1L), t - 1L), , drop = FALSE]), supports)
      turn <- if (i == 1L) 1 else sum(abs(w_l - h_loc)) / 2
      h_loc <- w_l
    }
    turn_loc[i] <- turn
    g <- sum(obs_loc[t, ] * h_loc)
    net_loc[i] <- (1 - turn * bps / 10000) * (1 + g) - 1
    h_loc <- h_loc * (1 + obs_loc[t, ]) / (1 + g)
  }
  list(dates = dates[oos], start = dates[train_n], weights = do.call(rbind, allocations),
       gross = gross, net = net, turnover = turnover, model = model,
       net_local_hedged = net_loc, turnover_local_hedged = turn_loc)
}

jobson_korkie_memmel_p <- function(r_i, r_bench) {
  # Test de igualdad de Sharpe (Jobson-Korkie con corrección de Memmel).
  # Limitación: supone retornos iid y aproximadamente normales.
  if (max(abs(r_i - r_bench)) < 1e-12) return(1)
  n <- length(r_i)
  s1 <- stats::sd(r_i); s2 <- stats::sd(r_bench)
  rho <- stats::cov(r_i, r_bench) / max(s1 * s2, 1e-12)
  sr1 <- mean(r_i) / max(s1, 1e-12); sr2 <- mean(r_bench) / max(s2, 1e-12)
  theta <- (1 / n) * (2 * (1 - rho) + 0.5 * (sr1^2 + sr2^2 - 2 * sr1 * sr2 * rho^2))
  2 * stats::pnorm(-abs((sr1 - sr2) / sqrt(max(theta, 1e-16))))
}

portfolio_metrics <- function(p, events, n_crisis) {
  years <- as.numeric(max(p$dates) - p$start) / 365.25
  per <- length(p$dates) / years
  bench <- p$net[, "Equiponderada"]
  one <- function(r, name, gross = NULL, turn = NULL) {
    w <- c(1, cumprod(1 + r))
    mu_ann <- mean(r) * per
    var_ann <- stats::var(r) * per
    data.frame(estrategia = name,
               CAGR_neto_pct = 100 * (utils::tail(w, 1L)^(1 / years) - 1),
               vol_anual_pct = 100 * stats::sd(r) * sqrt(per),
               Sharpe_anual = (mean(r) * per) / max(stats::sd(r) * sqrt(per), 1e-12),
               p_JobsonKorkie_vs_1N = jobson_korkie_memmel_p(r, bench),
               max_drawdown_pct = 100 * min(w / cummax(w) - 1),
               rotacion_anual_pct = if (is.null(turn)) NA_real_ else 100 * sum(turn) / years,
               CEQ_anual_gamma1_pct = 100 * (mu_ann - 0.5 * 1 * var_ann),
               CEQ_anual_gamma5_pct = 100 * (mu_ann - 0.5 * 5 * var_ann),
               stringsAsFactors = FALSE)
  }
  total <- do.call(rbind, lapply(colnames(p$net), function(s) one(p$net[, s], s, turn = p$turnover[, s])))
  hedge <- rbind(one(p$net[, "Historica_movil"], "MinVar_movil_USD_sin_cubrir", turn = p$turnover[, "Historica_movil"]),
                 one(p$net_local_hedged, "MinVar_movil_cubierta_teorica", turn = p$turnover_local_hedged),
                 one(p$net[, "Equiponderada"], "Equiponderada_USD_sin_cubrir", turn = p$turnover[, "Equiponderada"]))
  by_event <- do.call(rbind, lapply(seq_len(nrow(events)), function(i) {
    j <- utils::head(which(p$dates >= events$fecha[i]), n_crisis)
    if (length(j) < n_crisis) return(NULL)
    data.frame(evento = events$evento[i], estrategia = colnames(p$net),
               retorno_crisis_pct = 100 * (apply(1 + p$net[j, , drop = FALSE], 2L, prod) - 1),
               row.names = NULL, stringsAsFactors = FALSE)
  }))
  list(total = total, hedge = hedge, by_event = by_event)
}

model_diagnostics <- function(model, layer, z) {
  do.call(rbind, lapply(seq_along(model$fits), function(j) {
    fit <- model$fits[[j]]
    zj <- z[is.finite(z[, j]), j]
    data.frame(capa = layer, mercado = names(model$fits)[j],
               alpha_GARCH = fit$ab[1L], beta_GARCH = fit$ab[2L],
               persistencia_GARCH = sum(fit$ab),
               a_DCC = model$ab[1L], b_DCC = model$ab[2L], persistencia_DCC = sum(model$ab),
               p_LjungBox_z = stats::Box.test(zj, 10L, type = "Ljung-Box")$p.value,
               p_LjungBox_z2 = stats::Box.test(zj^2, 10L, type = "Ljung-Box")$p.value,
               stringsAsFactors = FALSE)
  }))
}

# ==== [B11] FIGURAS ===================================================
write_figures <- function(raw, adjusted, p, events, spill, exc, out) {
  png_open <- function(name, h = 900) grDevices::png(file.path(out, name), width = 1550, height = h, res = 140)
  plot_average <- function(z, title) {
    dcc <- rowMeans(z$dcc, na.rm = TRUE); mob <- rowMeans(z$mobile, na.rm = TRUE)
    rng <- range(c(dcc, mob), na.rm = TRUE)
    plot(z$dates, dcc, type = "l", col = "#1D4C77", lwd = 1.7,
         ylim = c(rng[1L], rng[2L] + 0.12 * diff(rng)),
         xlab = "", ylab = "Correlacion media", main = title)
    graphics::grid(col = "gray88", lty = 1)
    graphics::lines(z$dates, mob, col = "#A66324", lwd = 1.2)
    graphics::abline(v = as.numeric(events$fecha), lty = 3, col = "gray40")
    graphics::legend("topleft", c("DCC-GARCH", "Movil"), col = c("#1D4C77", "#A66324"),
                     lty = 1, lwd = 1.6, bty = "n", cex = 0.88)
  }
  png_open("correlacion_regional.png")
  tryCatch({
    graphics::par(mfrow = c(2, 1), mar = c(2.8, 4.6, 2.5, 1.2))
    plot_average(raw, "A. Retornos en USD")
    plot_average(adjusted, "B. Retornos en USD ajustados por S&P 500 y VIX")
  }, finally = grDevices::dev.off())

  wealth <- apply(p$net, 2L, function(y) cumprod(1 + y))
  cols <- c("#4A5565", "#9B2C2C", "#A66324", "#2B7A4B", "#6B46C1", "#2C7A7B", "#1D4C77")
  rng_w <- range(wealth, na.rm = TRUE)
  png_open("carteras_fuera_de_muestra.png", 820)
  tryCatch({
    graphics::par(mar = c(4, 4.8, 2.8, 1.2))
    plot(p$dates, wealth[, 1L], type = "n", ylim = c(rng_w[1L], rng_w[2L] * 1.18),
         log = "y", xlab = "Fecha",
         ylab = "Valor por 1 USD (escala log)", main = "Carteras fuera de muestra (neto de costos)")
    graphics::grid(col = "gray88", lty = 1)
    for (j in seq_len(ncol(wealth))) graphics::lines(p$dates, wealth[, j], col = cols[j], lwd = 1.6)
    graphics::abline(v = as.numeric(events$fecha), lty = 3, col = "gray45")
    graphics::legend("topleft", colnames(wealth), col = cols[seq_len(ncol(wealth))], lty = 1,
                     lwd = 1.8, bty = "n", cex = 0.8, ncol = 2)
  }, finally = grDevices::dev.off())

  rng_s <- range(spill$rolling$spillover_total, na.rm = TRUE)
  png_open("spillover_total_movil.png", 760)
  tryCatch({
    graphics::par(mar = c(4, 4.8, 2.8, 1.2))
    plot(spill$rolling$fecha, spill$rolling$spillover_total, type = "l", lwd = 1.7, col = "#1D4C77",
         ylim = c(rng_s[1L], rng_s[2L] + 0.08 * diff(rng_s)),
         xlab = "Fecha", ylab = "Indice de spillover total (%)",
         main = "Spillovers entre bolsas latinoamericanas (Diebold-Yilmaz, ventana movil)")
    graphics::grid(col = "gray88", lty = 1)
    graphics::abline(v = as.numeric(events$fecha), lty = 3, col = "gray40")
  }, finally = grDevices::dev.off())

  m <- stats::aggregate(cbind(corr_cola_negativa, corr_cola_positiva, corr_normal_benchmark) ~ umbral_sd,
                        exc, FUN = function(v) mean(v, na.rm = TRUE), na.action = stats::na.pass)
  png_open("correlaciones_excedencia.png", 760)
  tryCatch({
    graphics::par(mar = c(4, 4.8, 2.8, 1.2))
    graphics::matplot(m$umbral_sd, m[, -1L], type = "b", pch = 19, lty = 1, lwd = 1.7,
                      col = c("#9B2C2C", "#2B7A4B", "gray40"), xlab = "Umbral (desviaciones estandar)",
                      ylim = c(0, 1.30 * max(m[, -1L], na.rm = TRUE)),
                      ylab = "Correlacion media entre pares", main = "Correlacion en las colas (Longin-Solnik)")
    graphics::legend("topleft", c("Ambos caen", "Ambos suben", "Normal (benchmark)"),
                     col = c("#9B2C2C", "#2B7A4B", "gray40"), lty = 1, pch = 19, bty = "n")
  }, finally = grDevices::dev.off())
}

# ==== [B12] REGISTRO DE NÚMEROS DEL INFORME (TRAZABILIDAD) ============
# Cada cifra que va al informe se registra con un id. Al final se busca
# en este mismo archivo la etiqueta del bloque donde se calculó y se
# guarda la línea, así: id | descripcion | valor | etiqueta | archivo | linea.
new_registry <- function() {
  env <- new.env()
  env$rows <- list()
  env
}
note <- function(reg, id, descripcion, valor, etiqueta, fuente) {
  reg$rows[[length(reg$rows) + 1L]] <- data.frame(
    id = id, descripcion = descripcion, valor = as.character(valor),
    etiqueta_codigo = etiqueta, archivo_resultado = fuente, stringsAsFactors = FALSE)
}
finish_registry <- function(reg, code_file) {
  tab <- do.call(rbind, reg$rows)
  lines <- readLines(code_file, warn = FALSE)
  tab$archivo_codigo <- basename(code_file)
  tab$linea <- vapply(tab$etiqueta_codigo, function(tag) {
    hit <- grep(paste0("# ---- [", tag, "]"), lines, fixed = TRUE)
    if (!length(hit)) hit <- grep(paste0("[", tag, "]"), lines, fixed = TRUE)
    if (length(hit)) hit[1L] else NA_integer_
  }, integer(1L))
  if (anyNA(tab$linea)) stop("Etiquetas sin linea en el codigo: ",
                             paste(unique(tab$etiqueta_codigo[is.na(tab$linea)]), collapse = ", "))
  if (anyDuplicated(tab$id)) stop("Ids repetidos en numeros_informe.")
  tab
}

# ==== [B13] CORRIDA COMPLETA ==========================================
# Recibe PARAMETROS y CRISIS (de parametros.R) y genera todo resultados/.
check_parameters <- function(par) {
  ints <- c("ventana_movil", "ventana_factores", "ventana_pre", "ventana_crisis",
            "ventana_crisis_rob", "semanas_pre", "semanas_crisis", "replicas_bootstrap",
            "bloque_diario", "bloque_semanal", "rezagos_var", "horizonte_fevd",
            "ventana_spillover", "paso_spillover", "ventana_entrenamiento", "ventana_cov_movil")
  for (nm in ints) {
    v <- par[[nm]]
    if (length(v) != 1L || !is.finite(v) || v < 0 || v != round(v)) stop("Parametro invalido: ", nm)
  }
  if (par$ventana_crisis < 10L || par$ventana_pre < 30L) stop("Ventanas de crisis/pre demasiado cortas.")
  if (!(par$alfa > 0 && par$alfa < 0.5)) stop("alfa debe estar entre 0 y 0.5.")
  if (!(par$cuantil_cola > 0 && par$cuantil_cola < 0.5)) stop("cuantil_cola debe estar entre 0 y 0.5.")
  invisible(TRUE)
}

# Prepara la muestra igual para main.R y defensa.R (fechas, mercados, factores)
prepare_sample <- function(par, root = ".", strict_input = FALSE) {
  raw_path <- par$archivo_datos
  input <- if (file.exists(raw_path)) raw_path else file.path(root, raw_path)
  if (!file.exists(input)) {
    if (strict_input) stop("No se encontro el archivo de datos indicado: ", raw_path)
    alt <- find_fin443_input(root)                 # respaldo: base_unidas.csv o .xlsx
    message("   AVISO: no existe ", par$archivo_datos, "; se usa ", alt)
    input <- alt
  }
  dr <- if (is.null(par$fecha_inicio) && is.null(par$fecha_fin)) NULL else
    c(if (is.null(par$fecha_inicio)) "1900-01-01" else par$fecha_inicio,
      if (is.null(par$fecha_fin)) "2999-12-31" else par$fecha_fin)
  panel <- read_fin443(input, date_range = dr)
  markets <- panel$markets
  if (!is.null(par$mercados)) {
    bad <- setdiff(par$mercados, markets)
    if (length(bad)) stop("Mercados no encontrados en la base: ", paste(bad, collapse = ", "))
    markets <- par$mercados
    if (length(markets) < 2L) stop("Se necesitan al menos 2 mercados.")
  }
  valid <- stats::complete.cases(panel$factors)      # el primer dlog(VIX) es NA
  vix_vec <- if ("VIX" %in% names(panel$data)) as.double(panel$data$VIX[valid]) else rep(NA_real_, sum(valid))
  list(input = input, panel = panel, markets = markets, dates = panel$dates[valid],
       x = panel$usd[valid, markets, drop = FALSE], local = panel$local[valid, markets, drop = FALSE],
       fx = panel$fx[valid, markets, drop = FALSE], f = panel$factors[valid, , drop = FALSE],
       vix = vix_vec)
}

print_console_summary <- function(panel, dates, markets, diag_tab, chiang, full_dec, fr_sum,
                                  seed_tab, cps, bek, exc, coex, spill, met, numbers, out, elapsed) {
  cat("\n=====================================================================\n")
  cat("FIN443 | RESUMEN TRAZABLE DE RESULTADOS EN CONSOLA\n")
  cat("=====================================================================\n")
  cat(sprintf("[T0] Muestra: %s a %s | %d sesiones | %d mercados (%s)\n",
              format(min(dates)), format(max(dates)), length(dates), length(markets),
              paste(markets, collapse = ", ")))
  cat(sprintf("[T0] Limpieza: LOCF=%d | Duplicadas=%d | Desordenadas=%d | Fechas invalidas=%d | MD5=%s\n",
              panel$cleaning$total_na_imputados, panel$cleaning$fechas_duplicadas_colapsadas,
              panel$cleaning$filas_desordenadas_corregidas, panel$cleaning$fechas_invalidas_eliminadas,
              panel$cleaning$md5_base))
  cat("\n--- [T1] Parametros DCC-GARCH(1,1) y Diagnostico Ljung-Box ---\n")
  print(diag_tab[diag_tab$capa %in% c("USD_bruto", "USD_ajustado"),
                 c("capa", "mercado", "alpha_GARCH", "beta_GARCH", "a_DCC", "b_DCC",
                   "persistencia_DCC", "p_LjungBox_z", "p_LjungBox_z2")],
        digits = 4, row.names = FALSE)
  if (!is.null(chiang) && nrow(chiang)) {
    cat("\n--- [T1b] Regresiones DCC sobre Crisis (Chiang, Jeon y Li, 2007 | Promedio Regional) ---\n")
    ch_sub <- chiang[chiang$serie_correlacion == "Promedio_Regional",
                     c("capa", "variable_crisis", "coef_nivel_DCC", "p_HAC_nivel",
                       "coef_log_var_DCC", "p_HAC_log_var_DCC"), drop = FALSE]
    print(ch_sub, digits = 4, row.names = FALSE)
  }
  cat("\n--- [T2] Canal Cambiario (Boyer et al., 2006 / Bekaert et al., 2016) ---\n")
  print(full_dec[, c("par", "corr_usd_total", "aporte_bolsa_local", "aporte_tipo_cambio",
                     "aporte_cruzado_bolsa_fx", "proporcion_canal_cambiario_y_cruzado")],
        digits = 4, row.names = FALSE)
  cat("\n--- [T3] Forbes-Rigobon (Escenario Principal USD Ajustado) ---\n")
  print(fr_sum[fr_sum$escenario == "USD_ajustado_principal",
               c("evento", "pares", "cambio_bruto_promedio", "cambio_FR_promedio",
                 "pares_p_FR_bajo_alfa", "pares_FR_Holm_crisis", "pares_FR_Holm_escenario",
                 "pares_FR_bootstrap_bajo_alfa", "minimo_p_FR")],
        digits = 4, row.names = FALSE)
  if (!is.null(seed_tab) && nrow(seed_tab)) {
    cat("\n--- [T3b] Estabilidad del Bootstrap frente a Semillas ---\n")
    print(seed_tab, digits = 4, row.names = FALSE)
  }
  if (!is.null(cps$summary) && nrow(cps$summary)) {
    cat("\n--- [T3c] Corsetti, Pericoli y Sbracia (2005 | Ruido Idiosincratico lambda > 0) ---\n")
    print(cps$summary, digits = 4, row.names = FALSE)
  }
  if (!is.null(bek) && nrow(bek$factor_models)) {
    cat("\n--- [T3d] Modelo Multifactorial en Crisis Agrupadas (Bekaert et al., 2014) ---\n")
    ag_sub <- bek$factor_models[bek$factor_models$definicion_crisis == "Crisis_Agrupadas",
                                c("mercado", "gamma_Contagio_US", "gamma_Contagio_VIX",
                                  "gamma_Contagio_Regional", "p_Wald_Contagio",
                                  "VR_interdependencia_crisis_pct", "VR_contagio_betas_crisis_pct"),
                                drop = FALSE]
    print(ag_sub, digits = 4, row.names = FALSE)
    cat("\n--- [T3d] Dispersion Transversal CS_t (Bekaert et al., 2016) ---\n")
    print(bek$dispersion, digits = 4, row.names = FALSE)
  }
  cat("\n--- [T4] Colas (Longin-Solnik y Bae-Karolyi-Stulz) ---\n")
  exc_m <- stats::aggregate(cbind(corr_cola_negativa, corr_cola_positiva, corr_normal_benchmark,
                                  asimetria_neg_menos_pos, exceso_neg_sobre_normal) ~ umbral_sd,
                            exc, FUN = function(v) mean(v, na.rm = TRUE), na.action = stats::na.pass)
  print(exc_m, digits = 4, row.names = FALSE)
  print(coex$summary, digits = 4, row.names = FALSE)
  cat(sprintf("\n--- [T5] Spillovers de Diebold-Yilmaz (Total = %.2f%%) ---\n", spill$total))
  print(spill$table[, c("mercado", "desde_otros", "hacia_otros", "neto")], digits = 4, row.names = FALSE)
  cat("\n--- [T6] Carteras Fuera de Muestra (USD, neto de costos) ---\n")
  print(met$total, digits = 4, row.names = FALSE)
  cat("\n--- [T6] Cobertura Cambiaria Teorica (Ang y Bekaert, 2002) ---\n")
  print(met$hedge, digits = 4, row.names = FALSE)
  cat("\n--- [B12] Trazabilidad de Cifras del Informe (numeros_informe.csv) ---\n")
  print(numbers[, c("id", "valor", "etiqueta_codigo", "linea", "archivo_resultado")],
        digits = 5, row.names = FALSE)
  cat(sprintf("\nSalida: %s | Tiempo total: %.2f min\n", normalizePath(out, winslash = "/"), elapsed))
  cat("=====================================================================\n")
}

run_fin443 <- function(par, crisis, root = ".", code_file, strict_input = FALSE) {
  t_start <- Sys.time()
  check_parameters(par)
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")   # mismo generador en cualquier R
  set.seed(par$semilla)
  out <- file.path(root, par$carpeta_resultados)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  log_lines <- character()
  logm <- function(...) {
    msg <- paste0(...)
    log_lines <<- c(log_lines, paste(format(Sys.time(), "%H:%M:%S"), msg))
    message(msg)
  }
  reg <- new_registry()
  save <- function(df, name) {
    utils::write.csv(df, file.path(out, paste0(name, ".csv")), row.names = FALSE, na = "",
                     fileEncoding = "UTF-8")
  }

  # ---- [T0] Datos ----
  logm("1/7 Leyendo y auditando la base...")
  smp <- prepare_sample(par, root, strict_input = strict_input)
  panel <- smp$panel; markets <- smp$markets; dates <- smp$dates
  x <- smp$x; local <- smp$local; fx <- smp$fx; f <- smp$f; input <- smp$input
  audit <- audit_fin443(panel, markets = markets)
  logm("   Muestra: ", min(dates), " a ", max(dates), " | ", nrow(x), " sesiones | mercados: ",
       paste(markets, collapse = ", "))
  logm("   Limpieza: ", panel$cleaning$total_na_imputados, " datos imputados por LOCF, ",
       panel$cleaning$fechas_duplicadas_colapsadas, " fechas duplicadas, ",
       panel$cleaning$fechas_invalidas_eliminadas, " fechas invalidas.")

  events <- validate_events(crisis, dates, markets, par$ventana_pre, par$ventana_crisis_rob)
  if (length(attr(events, "descartadas"))) {
    logm("   AVISO: crisis sin ventana completa en la muestra (se omiten): ",
         paste(attr(events, "descartadas"), collapse = ", "))
  }
  note(reg, "N-muestra-desde", "Primera sesion de la muestra", min(dates), "T0", "muestra.csv")
  note(reg, "N-muestra-hasta", "Ultima sesion de la muestra", max(dates), "T0", "muestra.csv")
  note(reg, "N-muestra-sesiones", "Sesiones usadas (con factores)", nrow(x), "T0", "muestra.csv")
  note(reg, "N-mercados", "Numero de mercados", ncol(x), "T0", "muestra.csv")
  note(reg, "N-crisis", "Crisis analizadas", nrow(events), "T0", "episodios_analizados.csv")
  note(reg, "N-imputados-locf", "Datos imputados por LOCF", panel$cleaning$total_na_imputados, "T0", "auditoria_limpieza.csv")
  note(reg, "N-duplicadas", "Fechas duplicadas colapsadas", panel$cleaning$fechas_duplicadas_colapsadas, "T0", "auditoria_limpieza.csv")
  note(reg, "N-invalidas", "Fechas invalidas eliminadas", panel$cleaning$fechas_invalidas_eliminadas, "T0", "auditoria_limpieza.csv")
  note(reg, "N-md5-base", "Huella MD5 del archivo de entrada", panel$cleaning$md5_base, "T0", "muestra.csv")
  note(reg, "N-error-max-precios", "Error maximo en identidad r_USD = r_local + s y precios",
       max(audit$prices$error_maximo, na.rm = TRUE), "T0", "auditoria_precios.csv")

  # ---- [T1] Correlaciones móviles y DCC ----
  logm("2/7 Correlaciones moviles y DCC-GARCH (Engle, 2002)...")
  resid <- factor_paths(x, f, par$ventana_factores)
  ok <- stats::complete.cases(resid)
  raw_model <- fit_dcc(x)
  adj_model <- fit_dcc(resid[ok, , drop = FALSE])
  if (raw_model$convergencia != 0L || adj_model$convergencia != 0L) logm("   AVISO: el optimizador del DCC no convergio con L-BFGS-B; se uso Nelder-Mead.")
  raw <- correlation_paths(x, dates, raw_model, par$ventana_movil)
  adjusted <- correlation_paths(resid[ok, , drop = FALSE], dates[ok], adj_model, par$ventana_movil)
  by_crisis <- rbind(describe_events(raw, events, "USD_bruto", par$ventana_pre, par$ventana_crisis),
                     describe_events(adjusted, events, "USD_ajustado", par$ventana_pre, par$ventana_crisis))
  note(reg, "T1-a-DCC-bruto", "Parametro a del DCC (USD bruto)", raw_model$ab[1L], "T1", "parametros_y_diagnosticos.csv")
  note(reg, "T1-b-DCC-bruto", "Parametro b del DCC (USD bruto)", raw_model$ab[2L], "T1", "parametros_y_diagnosticos.csv")
  note(reg, "T1-corr-media-DCC", "Correlacion DCC media de la muestra (promedio de pares)",
       mean(raw$dcc), "T1", "correlaciones_USD_bruto.csv")
  for (ev in events$evento) {
    z <- by_crisis[by_crisis$capa == "USD_bruto" & by_crisis$evento == ev, ]
    note(reg, paste0("T1-cambioDCC-", ev), paste("Cambio medio DCC USD bruto,", ev),
         mean(z$cambio_dcc), "T1", "correlaciones_por_crisis.csv")
  }

  # ---- [T1b] Regresiones DCC de Chiang-Jeon-Li (2007) ----
  chiang <- chiang_dcc_regressions(list(USD_bruto = raw, USD_ajustado = adjusted),
                                   dates, smp$vix, events, par$ventana_crisis)
  if (!is.null(chiang) && nrow(chiang)) {
    for (ly in c("USD_bruto", "USD_ajustado")) {
      sub_ch <- chiang[chiang$capa == ly & chiang$serie_correlacion == "Promedio_Regional", , drop = FALSE]
      vix_r <- sub_ch[sub_ch$variable_crisis == "VIX_alto_q90", , drop = FALSE]
      if (nrow(vix_r)) {
        note(reg, paste0("T1b-VIX-", ly), paste("Coeficiente VIX alto en DCC,", ly),
             vix_r$coef_nivel_DCC[1L], "T1b", "chiang_dcc_regresiones.csv")
        note(reg, paste0("T1b-pVIX-", ly), paste("p-valor HAC VIX alto en DCC,", ly),
             vix_r$p_HAC_nivel[1L], "T1b", "chiang_dcc_regresiones.csv")
      }
      cr_r <- sub_ch[sub_ch$variable_crisis != "VIX_alto_q90", , drop = FALSE]
      note(reg, paste0("T1b-crisis-sig-", ly),
           paste("Crisis significativas (HAC p < alfa) en DCC promedio,", ly),
           sum(cr_r$p_HAC_nivel < par$alfa, na.rm = TRUE), "T1b", "chiang_dcc_regresiones.csv")
    }
  }

  # ---- [T2] Canal cambiario ----
  logm("3/7 Canal cambiario (descomposicion contable)...")
  fx_dec <- currency_equity_decomposition(dates, x, local, fx, events, par$ventana_pre, par$ventana_crisis)
  stopifnot(max(abs(fx_dec$pairs$suma_aportes_menos_total)) < 1e-10)   # identidad exacta
  full_dec <- fx_dec$pairs[fx_dec$pairs$regimen == "Muestra_Completa", ]
  for (k in seq_len(nrow(full_dec))) {
    note(reg, paste0("T2-propFX-", full_dec$par[k]),
         paste("Proporcion canal cambiario + cruzado, muestra completa,", full_dec$par[k]),
         full_dec$proporcion_canal_cambiario_y_cruzado[k], "T2", "descomposicion_correlacion_moneda_pares.csv")
  }
  note(reg, "T2-propFX-promedio", "Proporcion media canal cambiario + cruzado (todos los pares)",
       mean(full_dec$proporcion_canal_cambiario_y_cruzado, na.rm = TRUE), "T2",
       "descomposicion_correlacion_moneda_pares.csv")
  for (k in seq_len(nrow(fx_dec$countries))) {
    c_row <- fx_dec$countries[k, ]
    note(reg, paste0("T2-varLocal-", c_row$mercado), paste("% varianza bolsa local,", c_row$mercado),
         c_row$pct_var_bolsa_local, "T2", "descomposicion_varianza_moneda_pais.csv")
    note(reg, paste0("T2-varFX-", c_row$mercado), paste("% varianza tipo de cambio,", c_row$mercado),
         c_row$pct_var_fx, "T2", "descomposicion_varianza_moneda_pais.csv")
    note(reg, paste0("T2-varCruzada-", c_row$mercado), paste("% varianza cruzada bolsa-FX,", c_row$mercado),
         c_row$pct_var_cruzada, "T2", "descomposicion_varianza_moneda_pais.csv")
  }

  # ---- [T3] Contagio Forbes-Rigobon ----
  logm("4/7 Forbes-Rigobon: test analitico + bootstrap de robustez (B = ", par$replicas_bootstrap, ")...")
  weekly <- weekly_panel(dates, x, f)
  B <- par$replicas_bootstrap
  scen <- Filter(Negate(is.null), list(
    contrast_scenario("USD_ajustado_principal", dates, x, f, events, par$ventana_pre, par$ventana_crisis,
                      par$bloque_diario, B, par$semilla, par$alfa),
    contrast_scenario("USD_bruto", dates, x, NULL, events, par$ventana_pre, par$ventana_crisis,
                      par$bloque_diario, B, par$semilla, par$alfa),
    contrast_scenario("USD_ajustado_crisis_larga", dates, x, f, events, par$ventana_pre, par$ventana_crisis_rob,
                      par$bloque_diario, B, par$semilla, par$alfa),
    contrast_scenario("USD_ajustado_semanal", weekly$dates, weekly$x, weekly$f, events, par$semanas_pre,
                      par$semanas_crisis, par$bloque_semanal, B, par$semilla, par$alfa, weekly = TRUE)))
  fr <- do.call(rbind, scen)
  stopifnot(all(fr$p_FR >= 0 & fr$p_FR <= 1))
  if (B > 0L) stopifnot(all(fr$replicas_validas == B))
  fr_sum <- summarise_fr(fr, par$alfa)
  main_fr <- fr[fr$escenario == "USD_ajustado_principal", ]
  note(reg, "T3-pruebas-principal", "Numero de pruebas en el escenario principal", nrow(main_fr), "T3", "forbes_rigobon.csv")
  note(reg, "T3-sig-Holm-principal", "Pares con contagio FR (Holm escenario, 5%), escenario principal",
       sum(main_fr$p_FR_Holm_escenario < par$alfa), "T3", "forbes_rigobon.csv")
  note(reg, "T3-sig-sinajuste-principal", "Pares con p FR < alfa sin ajuste, escenario principal",
       sum(main_fr$p_FR < par$alfa), "T3", "forbes_rigobon.csv")
  for (s in unique(fr$escenario)) {
    z <- fr[fr$escenario == s, ]
    note(reg, paste0("T3-sigHolm-", s), paste("Pares con contagio FR (Holm escenario),", s),
         sum(z$p_FR_Holm_escenario < par$alfa), "T3", "resumen_forbes_rigobon.csv")
    note(reg, paste0("T3-sigBoot-", s), paste("Pares con p bootstrap FR < alfa,", s),
         sum(z$p_FR_bootstrap < par$alfa), "T3", "resumen_forbes_rigobon.csv")
  }
  for (ev in unique(main_fr$evento)) {
    z <- fr_sum[fr_sum$escenario == "USD_ajustado_principal" & fr_sum$evento == ev, ]
    note(reg, paste0("T3-cambioBruto-", ev), paste("Cambio medio de correlacion antes de FR,", ev),
         z$cambio_bruto_promedio, "T3", "resumen_forbes_rigobon.csv")
    note(reg, paste0("T3-cambioFR-", ev), paste("Cambio medio de correlacion corregida FR,", ev),
         z$cambio_FR_promedio, "T3", "resumen_forbes_rigobon.csv")
    note(reg, paste0("T3-pmin-", ev), paste("p FR minimo (analitico),", ev),
         z$minimo_p_FR, "T3", "resumen_forbes_rigobon.csv")
    note(reg, paste0("T3-sigHolmCrisis-", ev), paste("Pares FR significativos (Holm dentro de la crisis),", ev),
         z$pares_FR_Holm_crisis, "T3", "resumen_forbes_rigobon.csv")
  }
  fr_sig_raw <- main_fr[main_fr$p_FR < par$alfa, , drop = FALSE]
  for (k in seq_len(nrow(fr_sig_raw))) {
    r <- fr_sig_raw[k, ]
    note(reg, paste0("T3-pFR-", r$evento, "-", r$mercado_a, "__", r$mercado_b),
         paste("p FR analitico sin ajuste,", r$evento, r$mercado_a, r$mercado_b),
         r$p_FR, "T3", "forbes_rigobon.csv")
  }

  # ---- [T3b] Estabilidad del bootstrap frente a la semilla ----
  seed_rows <- list()
  if (B > 0L && length(par$semillas_robustez)) {
    for (sd_ in par$semillas_robustez) {
      z <- contrast_scenario("USD_ajustado_principal", dates, x, f, events, par$ventana_pre, par$ventana_crisis,
                             par$bloque_diario, B, sd_, par$alfa)
      seed_rows[[length(seed_rows) + 1L]] <- data.frame(
        semilla = sd_, pares_p_bootstrap_bajo_alfa = sum(z$p_FR_bootstrap < par$alfa),
        p_bootstrap_minimo = min(z$p_FR_bootstrap),
        max_dif_p_vs_semilla_principal = max(abs(z$p_FR_bootstrap - main_fr$p_FR_bootstrap)))
    }
  }
  seed_tab <- do.call(rbind, seed_rows)
  if (!is.null(seed_tab)) {
    note(reg, "T3b-maxdif-semillas", "Maxima diferencia del p bootstrap entre semillas",
         max(seed_tab$max_dif_p_vs_semilla_principal), "T3b", "estabilidad_semillas_bootstrap.csv")
  }

  # ---- [T3c] Corsetti-Pericoli-Sbracia (2005) ----
  cps <- contrast_cps_scenario(dates, x, f, events, par$ventana_pre, par$ventana_crisis, par$alfa)
  if (!is.null(cps$detail) && nrow(cps$detail)) {
    note(reg, "T3c-pruebas", "Numero de pruebas CPS (2005)", nrow(cps$detail), "T3c", "corsetti_pericoli_sbracia.csv")
    note(reg, "T3c-sig-sinajuste", "Pares con p CPS < alfa sin ajuste",
         sum(cps$detail$p_CPS < par$alfa), "T3c", "corsetti_pericoli_sbracia.csv")
    note(reg, "T3c-sig-Holm", "Pares con contagio CPS (Holm escenario)",
         sum(cps$detail$p_CPS_Holm_escenario < par$alfa), "T3c", "corsetti_pericoli_sbracia.csv")
    for (k in seq_len(nrow(cps$summary))) {
      s <- cps$summary[k, ]
      note(reg, paste0("T3c-excesoCPS-", s$evento), paste("Exceso medio sobre umbral CPS,", s$evento),
           s$exceso_CPS_promedio, "T3c", "resumen_corsetti_pericoli_sbracia.csv")
      note(reg, paste0("T3c-sigHolmCrisis-", s$evento), paste("Pares CPS significativos (Holm crisis),", s$evento),
           s$pares_CPS_Holm_crisis, "T3c", "resumen_corsetti_pericoli_sbracia.csv")
      note(reg, paste0("T3c-sigHolmEsc-", s$evento), paste("Pares CPS significativos (Holm escenario),", s$evento),
           s$pares_CPS_Holm_escenario, "T3c", "resumen_corsetti_pericoli_sbracia.csv")
    }
    cps_sig <- cps$detail[cps$detail$p_CPS_Holm_escenario < par$alfa, , drop = FALSE]
    for (k in seq_len(nrow(cps_sig))) {
      r <- cps_sig[k, ]
      note(reg, paste0("T3c-pCPS-", r$evento, "-", r$mercado_a, "__", r$mercado_b),
           paste("p CPS significativo (Holm escenario),", r$evento, r$mercado_a, r$mercado_b),
           r$p_CPS_Holm_escenario, "T3c", "corsetti_pericoli_sbracia.csv")
    }
  }

  # ---- [T3d] Bekaert et al. (2014, 2016) ----
  bek <- bekaert_factor_contagion(dates, x, f, smp$vix, events, par$ventana_crisis_rob)
  if (!is.null(bek)) {
    ag <- bek$factor_models[bek$factor_models$definicion_crisis == "Crisis_Agrupadas", , drop = FALSE]
    if (nrow(ag)) {
      note(reg, "T3d-Wald-sig-agrupadas", "Mercados con rechazo conjunto Wald (Crisis_Agrupadas)",
           sum(ag$p_Wald_Contagio < par$alfa, na.rm = TRUE), "T3d", "bekaert_contagio_factorial.csv")
      for (k in seq_len(nrow(ag))) {
        note(reg, paste0("T3d-pWald-", ag$mercado[k]), paste("p-valor Wald contagio multifactorial,", ag$mercado[k]),
             ag$p_Wald_Contagio[k], "T3d", "bekaert_contagio_factorial.csv")
        note(reg, paste0("T3d-VR-interdep-", ag$mercado[k]), paste("% varianza explicada por interdependencia,", ag$mercado[k]),
             ag$VR_interdependencia_crisis_pct[k], "T3d", "bekaert_contagio_factorial.csv")
        note(reg, paste0("T3d-VR-contagio-", ag$mercado[k]), paste("% varianza explicada por betas de contagio,", ag$mercado[k]),
             ag$VR_contagio_betas_crisis_pct[k], "T3d", "bekaert_contagio_factorial.csv")
      }
    }
    cs_row <- bek$dispersion[bek$dispersion$termino == "Crisis_Agrupadas", , drop = FALSE]
    if (nrow(cs_row)) {
      note(reg, "T3d-CS-coef-crisis", "Efecto Crisis_Agrupadas en dispersion transversal CS_t",
           cs_row$coeficiente[1L], "T3d", "bekaert_dispersion_transversal.csv")
      note(reg, "T3d-CS-p-crisis", "p-valor HAC Crisis_Agrupadas en CS_t",
           cs_row$p_HAC[1L], "T3d", "bekaert_dispersion_transversal.csv")
    }
  }

  # ---- [T4] Colas ----
  logm("5/7 Colas: Longin-Solnik y coexcedencias de Bae-Karolyi-Stulz...")
  exc <- exceedance_correlations(x, par$umbrales_excedencia, par$simulaciones_normal, par$semilla)
  coex <- coexceedances(x, dates, events, par$cuantil_cola, par$ventana_crisis)
  for (th in par$umbrales_excedencia) {
    z <- exc[exc$umbral_sd == th, ]
    note(reg, paste0("T4-neg-", th), paste("Correlacion media cola negativa, umbral", th, "sd"),
         mean(z$corr_cola_negativa, na.rm = TRUE), "T4", "correlaciones_excedencia.csv")
    note(reg, paste0("T4-pos-", th), paste("Correlacion media cola positiva, umbral", th, "sd"),
         mean(z$corr_cola_positiva, na.rm = TRUE), "T4", "correlaciones_excedencia.csv")
    note(reg, paste0("T4-normal-", th), paste("Correlacion media benchmark normal, umbral", th, "sd"),
         mean(z$corr_normal_benchmark, na.rm = TRUE), "T4", "correlaciones_excedencia.csv")
  }
  for (k in seq_len(nrow(coex$summary))) {
    s <- coex$summary[k, ]
    note(reg, paste0("T4-coex-", s$cola, "-", s$muestra),
         paste("% de dias con 2+ mercados en la cola", s$cola, "-", s$muestra),
         s$pct_dias_2_o_mas, "T4", "coexcedencias_resumen.csv")
    note(reg, paste0("T4-coex-probcond-", s$cola, "-", s$muestra),
         paste("Probabilidad condicional 2+ dado 1+ en cola", s$cola, "-", s$muestra),
         s$prob_2_o_mas_dado_1_o_mas, "T4", "coexcedencias_resumen.csv")
  }

  # ---- [T5] Spillovers ----
  logm("6/7 Spillovers de Diebold-Yilmaz...")
  spill <- spillover_analysis(x, dates, par$rezagos_var, par$horizonte_fevd,
                              par$ventana_spillover, par$paso_spillover)
  note(reg, "T5-spill-total", "Indice de spillover total, muestra completa (%)", spill$total, "T5", "spillover_tabla.csv")
  for (k in seq_len(nrow(spill$table))) {
    st <- spill$table[k, ]
    note(reg, paste0("T5-desde-", st$mercado), paste("Spillover recibido desde otros (%),", st$mercado),
         st$desde_otros, "T5", "spillover_tabla.csv")
    note(reg, paste0("T5-hacia-", st$mercado), paste("Spillover transmitido hacia otros (%),", st$mercado),
         st$hacia_otros, "T5", "spillover_tabla.csv")
    note(reg, paste0("T5-neto-", st$mercado), paste("Spillover neto (%),", st$mercado),
         st$neto, "T5", "spillover_tabla.csv")
  }
  note(reg, "T5-spill-movil-media", "Spillover total movil, promedio (%)", mean(spill$rolling$spillover_total), "T5", "spillover_movil.csv")
  note(reg, "T5-spill-movil-max", "Spillover total movil, maximo (%)", max(spill$rolling$spillover_total), "T5", "spillover_movil.csv")
  note(reg, "T5-spill-movil-fechamax", "Fecha del maximo spillover movil",
       spill$rolling$fecha[which.max(spill$rolling$spillover_total)], "T5", "spillover_movil.csv")

  # ---- [T6] Carteras ----
  logm("7/7 Carteras fuera de muestra...")
  usd_all <- panel$usd[, markets, drop = FALSE]
  loc_all <- panel$local[, markets, drop = FALSE]
  port <- portfolio_backtest(usd_all, panel$dates, loc_all, panel$factors,
                             par$ventana_entrenamiento, par$ventana_cov_movil, par$costo_bps)
  met <- portfolio_metrics(port, events, par$ventana_crisis)
  w_sum <- stats::aggregate(peso ~ fecha + estrategia, port$weights, sum)
  stopifnot(all(is.finite(port$net)), all(abs(w_sum$peso - 1) < 1e-8))
  for (k in seq_len(nrow(met$total))) {
    s <- met$total[k, ]
    for (col in c("CAGR_neto_pct", "vol_anual_pct", "Sharpe_anual", "p_JobsonKorkie_vs_1N",
                  "max_drawdown_pct", "rotacion_anual_pct", "CEQ_anual_gamma5_pct")) {
      note(reg, paste0("T6-", s$estrategia, "-", col), paste(col, "-", s$estrategia), s[[col]], "T6", "carteras_metricas.csv")
    }
  }
  for (k in seq_len(nrow(met$hedge))) {
    note(reg, paste0("T6-cobertura-", met$hedge$estrategia[k]), paste("Volatilidad anual -", met$hedge$estrategia[k]),
         met$hedge$vol_anual_pct[k], "T6", "carteras_cobertura_cambiaria.csv")
    note(reg, paste0("T6-cobertura-CEQ5-", met$hedge$estrategia[k]), paste("CEQ gamma=5 -", met$hedge$estrategia[k]),
         met$hedge$CEQ_anual_gamma5_pct[k], "T6", "carteras_cobertura_cambiaria.csv")
  }

  diag_tab <- rbind(
    model_diagnostics(raw_model, "USD_bruto", raw$z),
    model_diagnostics(adj_model, "USD_ajustado", adjusted$z),
    model_diagnostics(port$model, "Carteras_entrenamiento",
                      dcc_path(port$model, usd_all[seq_len(par$ventana_entrenamiento), , drop = FALSE])$z)
  )
  for (k in seq_len(nrow(diag_tab))) {
    dk <- diag_tab[k, ]
    if (dk$capa %in% c("USD_bruto", "USD_ajustado")) {
      note(reg, paste0("T1-LB-", dk$capa, "-", dk$mercado),
           paste("Ljung-Box(10) p-valor residuos z,", dk$capa, dk$mercado),
           dk$p_LjungBox_z, "T1", "parametros_y_diagnosticos.csv")
    }
  }

  # ---- Guardar resultados ----
  logm("Escribiendo tablas y figuras...")
  save(data.frame(desde = min(dates), hasta = max(dates), sesiones = nrow(x),
                  mercados = paste(markets, collapse = ", "), n_pares = choose(ncol(x), 2L),
                  replicas_bootstrap = B, semilla = par$semilla,
                  md5_base = panel$cleaning$md5_base), "muestra")
  save(audit$cleaning, "auditoria_limpieza")
  save(audit$imputation, "auditoria_locf")
  save(audit$series, "auditoria_series")
  save(audit$prices, "auditoria_precios")
  save(events, "episodios_analizados")
  save(data.frame(parametro = names(par), valor = vapply(par, function(v) paste(v, collapse = ";"), "")),
       "parametros_usados")
  save(diag_tab, "parametros_y_diagnosticos")
  save(data.frame(fecha = raw$dates, setNames(as.data.frame(raw$mobile), paste0("Movil_", colnames(raw$mobile))),
                  setNames(as.data.frame(raw$dcc), paste0("DCC_", colnames(raw$dcc)))), "correlaciones_USD_bruto")
  save(data.frame(fecha = adjusted$dates, setNames(as.data.frame(adjusted$mobile), paste0("Movil_", colnames(adjusted$mobile))),
                  setNames(as.data.frame(adjusted$dcc), paste0("DCC_", colnames(adjusted$dcc)))), "correlaciones_USD_ajustado")
  save(by_crisis, "correlaciones_por_crisis")
  if (!is.null(chiang) && nrow(chiang)) save(chiang, "chiang_dcc_regresiones")
  save(fx_dec$countries, "descomposicion_varianza_moneda_pais")
  save(fx_dec$pairs, "descomposicion_correlacion_moneda_pares")
  save(fr, "forbes_rigobon")
  save(fr_sum, "resumen_forbes_rigobon")
  if (!is.null(seed_tab)) save(seed_tab, "estabilidad_semillas_bootstrap")
  if (!is.null(cps$detail) && nrow(cps$detail)) {
    save(cps$detail, "corsetti_pericoli_sbracia")
    save(cps$summary, "resumen_corsetti_pericoli_sbracia")
  }
  if (!is.null(bek)) {
    save(bek$factor_models, "bekaert_contagio_factorial")
    save(bek$dispersion, "bekaert_dispersion_transversal")
  }
  save(exc, "correlaciones_excedencia")
  save(coex$counts, "coexcedencias_conteo")
  save(coex$summary, "coexcedencias_resumen")
  save(spill$table, "spillover_tabla")
  save(spill$rolling, "spillover_movil")
  save(met$total, "carteras_metricas")
  save(met$hedge, "carteras_cobertura_cambiaria")
  save(met$by_event, "carteras_por_crisis")
  save(port$weights, "carteras_pesos")
  save(data.frame(fecha = port$dates, port$net), "carteras_retornos_netos")
  write_figures(raw, adjusted, port, events, spill, exc, out)

  numbers <- finish_registry(reg, code_file)
  save(numbers, "numeros_informe")
  elapsed <- as.numeric(difftime(Sys.time(), t_start, units = "mins"))
  logm(sprintf("Listo. Tiempo total: %.2f minutos. Cifras del informe: %d (numeros_informe.csv).",
               elapsed, nrow(numbers)))
  writeLines(c("BITACORA DE EJECUCION FIN443", paste("Base:", par$archivo_datos), paste("md5:", panel$cleaning$md5_base),
               log_lines, "", "PARAMETROS:", paste(names(par), vapply(par, function(v) paste(v, collapse = ";"), ""), sep = " = "),
               "", "SESION DE R:", utils::capture.output(utils::sessionInfo())),
             file.path(out, "bitacora_ejecucion.txt"), useBytes = TRUE)
  print_console_summary(panel, dates, markets, diag_tab, chiang, full_dec, fr_sum, seed_tab,
                        cps, bek, exc, coex, spill, met, numbers, out, elapsed)
  invisible(list(fr = fr, fr_sum = fr_sum, chiang = chiang, cps = cps, bek = bek,
                 numbers = numbers, events = events))
}
