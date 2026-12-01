# ------------------------------------------------------------------------------
# padronizar_coordenadas_sirgas2000()
# Converte coordenadas em formatos variados (GMS, graus decimais, UTM) para
# SIRGAS 2000, em duas formas:
#   - graus decimais (EPSG:4674)          -> decimalLongitude / decimalLatitude
#   - UTM fuso 23 Sul (EPSG:31983)        -> utm_easting / utm_northing
#
# Mesmo formato de padronizar_coordenadas() (versão WGS84). Diferenças:
#   - o destino é SIRGAS 2000, não WGS84;
#   - decimais já preenchidos também são convertidos, a partir do datum
#     informado em geodeticDatum (WGS84 quando vazio).
#
# Linhas com verbatimSRS sem datum (ex.: "UTM 23K", "23K", "Fuso 23") ou com
# verbatimSRS vazio NÃO são descartadas: o datum vem de datum_padrao, o fuso
# de fuso_utm (quando o SRS não traz o fuso) e, se o SRS estiver vazio, o tipo
# (UTM ou graus) é deduzido pela faixa dos valores. Toda suposição fica
# registrada em obs_coordenada, para conferência.
#
# Requer: sf
# ------------------------------------------------------------------------------

library(sf)

# ---- Auxiliar 1: texto geográfico (GMS ou decimal) -> número + hemisfério ----
.texto_para_decimal <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x <- gsub(",", ".", x)                       # vírgula decimal -> ponto

  # Hemisfério: N, S, E, W, L (leste) ou O (oeste), no início ou no fim
  hemi <- ifelse(grepl("[NSEWLO]\\s*$", x), sub(".*([NSEWLO])\\s*$", "\\1", x),
                 ifelse(grepl("^\\s*[NSEWLO]", x), sub("^\\s*([NSEWLO]).*", "\\1", x),
                        NA_character_))

  negativo <- grepl("^\\s*-", x) | hemi %in% c("S", "W", "O")

  numeros <- regmatches(x, gregexpr("[0-9]+(\\.[0-9]+)?", x))
  valor <- vapply(numeros, function(n) {
    n <- as.numeric(n)
    if (length(n) == 0 || length(n) > 3) return(NA_real_)
    n <- c(n, 0, 0)[1:3]                       # completa minutos/segundos
    n[1] + n[2] / 60 + n[3] / 3600
  }, numeric(1))

  valor[!is.na(valor) & negativo] <- -valor[!is.na(valor) & negativo]
  list(valor = valor, hemi = hemi)
}

# ---- Auxiliar 2: texto UTM -> número ----
# Remove letras e unidades ("739304 mE", "7461074N"), separador de milhar
# ("739.304", "7.461.074", "7,461,074") e usa vírgula/ponto final como decimal
.utm_num <- function(v) {
  v <- toupper(gsub("\\s", "", as.character(v)))
  v <- gsub("[^0-9.,-]", "", v)
  v <- gsub("[.,](?=\\d{3}([.,]|$))", "", v, perl = TRUE)
  suppressWarnings(as.numeric(gsub(",", ".", v)))
}

# ---- Auxiliar 3: SRS -> EPSG de origem ----
# datum_padrao: usado quando o SRS não cita datum ("UTM 23K", "23K")
# fuso_padrao:  usado quando o SRS diz UTM mas não traz o fuso
.srs_para_epsg <- function(srs, hemisferio_padrao = "S",
                           datum_padrao = "SIRGAS2000", fuso_padrao = 23L) {
  s <- toupper(gsub("\\s+", " ", trimws(as.character(srs))))
  s <- chartr("ÁÀÂÃÉÊÍÓÔÕÚÇ", "AAAAEEIOOOUC", s)
  vazio <- is.na(s) | s == ""

  datum <- ifelse(grepl("SIRGAS", s), "SIRGAS2000",
                  ifelse(grepl("SAD", s), "SAD69",
                         ifelse(grepl("CORREGO|ALEGRE", s), "CORREGO",
                                ifelse(grepl("WGS", s), "WGS84", NA_character_))))
  datum_assumido <- !vazio & is.na(datum)
  datum[datum_assumido] <- datum_padrao

  # Tira os nomes de datum antes de procurar fuso e banda: os números de
  # "SIRGAS 2000" / "WGS84" / "SAD69" seriam lidos como fuso
  s2 <- gsub("SIRGAS ?2000|SIRGAS|WGS ?-?84|WGS|SAD ?-?69|SAD|CORREGO ?ALEGRE|DATUM", " ", s)

  # UTM: "UTM 23K", "UTM K23", "UTM zona 23 S", "Fuso 23", ou só "23K" / "K23"
  e_utm <- !vazio & (grepl("UTM|FUSO|ZONA", s2) |
                       grepl("^\\s*\\d{1,2}\\s*[C-X]\\s*$", s2) |
                       grepl("^\\s*[C-X]\\s*\\d{1,2}\\s*$", s2))

  apos_utm <- sub(".*(UTM|FUSO|ZONA)", "", s2)
  zona <- suppressWarnings(as.integer(sub("^[^0-9]*([0-9]{1,2}).*", "\\1", apos_utm)))
  zona[!grepl("[0-9]", apos_utm)] <- NA
  fuso_assumido <- e_utm & is.na(zona)
  zona[fuso_assumido] <- fuso_padrao

  letra <- ifelse(grepl("[A-Z] *[0-9]{1,2}", apos_utm),
                  sub("^[^A-Z]*([A-Z]) *[0-9]{1,2}.*", "\\1", apos_utm),
                  ifelse(grepl("[0-9]{1,2} *[A-Z]", apos_utm),
                         sub("^[^0-9]*[0-9]{1,2} *([A-Z]).*", "\\1", apos_utm),
                         NA_character_))
  # "S" é lido como Sul; letras C a M são bandas do hemisfério sul
  sul <- ifelse(is.na(letra), hemisferio_padrao == "S",
                letra == "S" | letra %in% LETTERS[3:13])

  epsg <- rep(NA_integer_, length(s))
  # Geográficas
  epsg[!e_utm & datum %in% "WGS84"]      <- 4326L
  epsg[!e_utm & datum %in% "SIRGAS2000"] <- 4674L
  epsg[!e_utm & datum %in% "SAD69"]      <- 4618L
  epsg[!e_utm & datum %in% "CORREGO"]    <- 4225L
  # UTM
  i <- e_utm & !is.na(zona)
  epsg[i & datum %in% "WGS84"      &  sul] <- 32700L + zona[i & datum %in% "WGS84"      &  sul]
  epsg[i & datum %in% "WGS84"      & !sul] <- 32600L + zona[i & datum %in% "WGS84"      & !sul]
  epsg[i & datum %in% "SIRGAS2000" &  sul] <- 31960L + zona[i & datum %in% "SIRGAS2000" &  sul]
  epsg[i & datum %in% "SAD69"      &  sul] <- 29170L + zona[i & datum %in% "SAD69"      &  sul]
  epsg[i & datum %in% "CORREGO"    &  sul] <- 22500L + zona[i & datum %in% "CORREGO"    &  sul]

  list(epsg = epsg, utm = e_utm, vazio = vazio,
       datum_assumido = datum_assumido, fuso_assumido = fuso_assumido)
}

# ---- Auxiliar 4: geodeticDatum já preenchido -> EPSG ----
# Aceita "EPSG:4326", "WGS84", "SIRGAS 2000", "SAD69"; vazio = WGS84
.datum_para_epsg <- function(datum) {
  d <- toupper(trimws(as.character(datum)))
  epsg <- suppressWarnings(as.integer(
    ifelse(grepl("EPSG\\s*:?\\s*\\d+", d), sub(".*EPSG\\s*:?\\s*(\\d+).*", "\\1", d), NA)))
  sem_codigo <- is.na(epsg)
  epsg[sem_codigo] <- .srs_para_epsg(d[sem_codigo], datum_padrao = "WGS84")$epsg
  epsg[is.na(epsg)] <- 4326L
  epsg
}

# ---- Auxiliar 5: acrescenta uma observação sem apagar a anterior ----
.add_obs <- function(obs, i, txt) {
  i <- which(i)
  if (length(txt) > 1) txt <- txt[i]
  obs[i] <- ifelse(is.na(obs[i]), txt, paste0(obs[i], "; ", txt))
  obs
}

# ---- Função principal ----
padronizar_coordenadas_sirgas2000 <- function(df,
                                              col_lon = "verbatimLongitude",
                                              col_lat = "verbatimLatitude",
                                              col_srs = c("verbatimSRS", "verbatimSrc",
                                                          "verbatimCoordinateSystem"),
                                              col_dec_lon = "decimalLongitude",
                                              col_dec_lat = "decimalLatitude",
                                              epsg_geo = 4674L,    # SIRGAS 2000
                                              epsg_utm = 31983L,   # SIRGAS 2000 / UTM 23S
                                              fuso_utm = 23L,
                                              hemisferio_padrao = "S",
                                              datum_padrao = "SIRGAS2000",
                                              corrigir_inversao = TRUE) {

  n <- nrow(df)

  # Coluna de SRS: a primeira de col_srs que existir, sem diferenciar
  # maiúsculas. Se nenhuma existir, segue com SRS vazio e deduz pelos valores.
  achar_col <- function(nomes) {
    hit <- names(df)[match(tolower(nomes), tolower(names(df)))]
    hit <- hit[!is.na(hit)]
    if (length(hit)) hit[1] else NA_character_
  }
  col_srs_ok <- achar_col(col_srs)
  if (is.na(col_srs_ok)) {
    warning("Coluna de SRS não encontrada (", paste(col_srs, collapse = ", "),
            "); o SRS será deduzido pelos valores.",
            call. = FALSE)
    srs_txt <- rep(NA_character_, n)
  } else {
    srs_txt <- as.character(df[[col_srs_ok]])
  }

  # ---- Decimais já preenchidos: serão convertidos a partir do seu datum ----
  .num <- function(v) suppressWarnings(as.numeric(gsub(",", ".", as.character(v))))
  dec_lon0 <- if (col_dec_lon %in% names(df)) .num(df[[col_dec_lon]]) else rep(NA_real_, n)
  dec_lat0 <- if (col_dec_lat %in% names(df)) .num(df[[col_dec_lat]]) else rep(NA_real_, n)
  datum0   <- if ("geodeticDatum" %in% names(df)) as.character(df$geodeticDatum) else rep(NA_character_, n)

  ja_ok <- !is.na(dec_lon0) & !is.na(dec_lat0) &
    abs(dec_lat0) <= 90 & abs(dec_lon0) <= 180 &
    !(dec_lat0 == 0 & dec_lon0 == 0)          # 0,0 costuma ser erro de digitação
  epsg_dec0 <- .datum_para_epsg(datum0)

  lon <- .texto_para_decimal(df[[col_lon]])
  lat <- .texto_para_decimal(df[[col_lat]])
  srs <- .srs_para_epsg(srs_txt, hemisferio_padrao, datum_padrao, fuso_utm)

  x <- lon$valor
  y <- lat$valor
  xu <- .utm_num(df[[col_lon]])
  yu <- .utm_num(df[[col_lat]])

  # ---- SRS vazio: deduz UTM ou graus pela faixa dos valores ----
  parece_utm <- !is.na(xu) & !is.na(yu) &
    ((xu > 1e5 & xu < 9e5 & yu > 1e6 & yu < 1e7) |
       (yu > 1e5 & yu < 9e5 & xu > 1e6 & xu < 1e7))
  parece_geo <- !is.na(x) & !is.na(y) & abs(x) <= 180 & abs(y) <= 180
  ded_utm <- srs$vazio & parece_utm
  ded_geo <- srs$vazio & !parece_utm & parece_geo
  epsg_padrao_geo <- .srs_para_epsg(datum_padrao)$epsg
  epsg_padrao_utm <- .srs_para_epsg(paste("UTM", fuso_utm, hemisferio_padrao, datum_padrao))$epsg
  srs$utm[ded_utm]  <- TRUE
  srs$epsg[ded_utm] <- epsg_padrao_utm
  srs$epsg[ded_geo] <- epsg_padrao_geo

  x[srs$utm] <- xu[srs$utm]
  y[srs$utm] <- yu[srs$utm]

  invertido <- rep(FALSE, n)

  if (corrigir_inversao) {
    # UTM: northing (sul) tem 7 dígitos; easting fica entre ~166 mil e 834 mil
    inv_utm <- srs$utm & !is.na(x) & !is.na(y) & x > 1e6 & y < 1e6
    # Geográficas: pela letra do hemisfério
    inv_letra <- !srs$utm & (lon$hemi %in% c("N", "S") | lat$hemi %in% c("E", "W", "L", "O"))
    # Geográficas sem letra: no Brasil |longitude| > |latitude|
    inv_mag <- !srs$utm & is.na(lon$hemi) & is.na(lat$hemi) &
      !is.na(x) & !is.na(y) & abs(y) > abs(x)
    invertido <- inv_utm | inv_letra | inv_mag
    tmp <- x[invertido]; x[invertido] <- y[invertido]; y[invertido] <- tmp
  }

  obs <- rep(NA_character_, n)

  # UTM fora da faixa possível: provável erro de separador ou de digitação
  utm_ruim <- srs$utm & !is.na(x) & !is.na(y) &
    (x < 100000 | x > 900000 | y < 0 | y > 10000000)
  obs[utm_ruim] <- "UTM fora da faixa (verificar separadores)"
  x[utm_ruim] <- NA

  obs[(is.na(x) | is.na(y)) & is.na(obs) & !ja_ok] <- "coordenada ausente ou ilegível"
  obs[is.na(srs$epsg) & is.na(obs) & !ja_ok] <- "SRS não reconhecido"

  ok <- !is.na(x) & !is.na(y) & !is.na(srs$epsg) & !ja_ok

  # ---- Origem de cada linha: verbatim (ok) ou decimal já preenchido (ja_ok) ----
  x_or    <- ifelse(ja_ok, dec_lon0, x)
  y_or    <- ifelse(ja_ok, dec_lat0, y)
  epsg_or <- ifelse(ja_ok, epsg_dec0, srs$epsg)
  conv    <- ok | ja_ok

  out_lon <- rep(NA_real_, n)
  out_lat <- rep(NA_real_, n)
  out_e   <- rep(NA_real_, n)
  out_n   <- rep(NA_real_, n)

  for (cod in unique(epsg_or[conv])) {
    i <- which(conv & epsg_or == cod)
    pts <- st_as_sf(data.frame(x = x_or[i], y = y_or[i]),
                    coords = c("x", "y"), crs = cod)

    # graus decimais SIRGAS 2000
    if (cod == epsg_geo) {
      out_lon[i] <- x_or[i]; out_lat[i] <- y_or[i]
    } else {
      geo <- st_coordinates(st_transform(pts, epsg_geo))
      out_lon[i] <- geo[, "X"]; out_lat[i] <- geo[, "Y"]
    }

    # UTM SIRGAS 2000
    if (cod == epsg_utm) {
      out_e[i] <- x_or[i]; out_n[i] <- y_or[i]
    } else {
      utm <- st_coordinates(st_transform(pts, epsg_utm))
      out_e[i] <- utm[, "X"]; out_n[i] <- utm[, "Y"]
    }
  }

  # Checagem final de amplitude
  fora <- !is.na(out_lat) & (abs(out_lat) > 90 | abs(out_lon) > 180)
  out_lon[fora] <- NA; out_lat[fora] <- NA
  out_e[fora]   <- NA; out_n[fora]   <- NA
  obs[fora] <- "fora da amplitude válida"

  obs[invertido & is.na(obs)] <- "colunas lat/lon estavam invertidas"
  obs[ja_ok & epsg_dec0 == epsg_geo] <- "mantido: decimal já em SIRGAS 2000"
  obs[ja_ok & epsg_dec0 != epsg_geo] <-
    paste0("decimal já preenchido, convertido de EPSG:", epsg_dec0[ja_ok & epsg_dec0 != epsg_geo])

  # Suposições feitas sobre o SRS (só nas linhas convertidas a partir do verbatim)
  obs <- .add_obs(obs, ok & srs$datum_assumido,
                  paste0("SRS sem datum, assumido ", datum_padrao))
  obs <- .add_obs(obs, ok & srs$fuso_assumido,
                  paste0("SRS sem fuso, assumido fuso ", fuso_utm))
  obs <- .add_obs(obs, ok & ded_utm,
                  paste0("SRS vazio, deduzido UTM fuso ", fuso_utm, " ", datum_padrao))
  obs <- .add_obs(obs, ok & ded_geo,
                  paste0("SRS vazio, deduzido graus ", datum_padrao))

  # Pontos fora do fuso: UTM calculado mesmo assim, mas com distorção maior
  fuso <- as.integer(floor((out_lon + 180) / 6) + 1)
  fora_fuso <- !is.na(fuso) & fuso != fuso_utm
  obs <- .add_obs(obs, fora_fuso,
                  paste0("fora do fuso ", fuso_utm, " (fuso ", fuso, ")"))

  df[[col_dec_lon]] <- round(out_lon, 6)
  df[[col_dec_lat]] <- round(out_lat, 6)
  df$geodeticDatum  <- ifelse(is.na(out_lon), NA, paste0("EPSG:", epsg_geo))
  df$utm_easting    <- round(out_e, 2)
  df$utm_northing   <- round(out_n, 2)
  df$utm_crs        <- ifelse(is.na(out_e), NA, paste0("EPSG:", epsg_utm))
  df$epsg_origem    <- ifelse(conv, epsg_or, srs$epsg)
  df$obs_coordenada <- obs
  df
}
