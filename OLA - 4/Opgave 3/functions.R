#===============================================================================
# functions.R — Fælles hjælpefunktioner til Opgave 3.1 - 3.5
# Indlæses med: source("functions.R")
#===============================================================================
library(httr)
library(jsonlite)
library(dplyr)
library(leaflet)

baseurl   <- "https://opensky-network.org/api"
endpointS <- "/states/all"
endpointT <- "/tracks/all"

# Erstatter manglende JSON-værdier (NULL) med NA
or_na <- function(x) {
  if (is.null(x)) NA else x
}

#===============================================================================
# API-funktioner (OpenSky)
#===============================================================================

# Henter alle fly i en bounding box: c(lamin = ..., lamax = ..., lomin = ..., lomax = ...)
hent_states <- function(box, token) {
  fullurl <- paste0(
    baseurl, endpointS,
    "?lamin=", box["lamin"], "&lomin=", box["lomin"],
    "&lamax=", box["lamax"], "&lomax=", box["lomax"]
  )
  
  res <- GET(fullurl, add_headers(Authorization = paste("Bearer", token)))
  if (status_code(res) != 200) {
    stop("Fejl ved /states/all. Statuskode: ", status_code(res))
  }
  
  resretval <- fromJSON(content(res, as = "text", encoding = "UTF-8"))
  if (is.null(resretval$states) || length(resretval$states) == 0) {
    return(data.frame())
  }
  
  statedf <- as.data.frame(resretval$states)
  
  # Tydelige kolonnenavne i stedet for V1, V2, V3 ...
  colnames(statedf)[1:17] <- c(
    "icao24", "callsign", "origin_country", "time_position",
    "last_contact", "longitude", "latitude", "baro_altitude",
    "on_ground", "velocity", "true_track", "vertical_rate",
    "sensors", "geo_altitude", "squawk", "spi", "position_source"
  )
  
  return(statedf)
}

# Henter det aktuelle track for ét fly (icao24). Returnerer NULL hvis intet track findes.
hent_track <- function(icao, token) {
  turl <- paste0(baseurl, endpointT, "?icao24=", icao, "&time=0")
  res  <- GET(turl, add_headers(Authorization = paste("Bearer", token)))
  
  if (status_code(res) != 200) {
    message("  Intet track (statuskode: ", status_code(res), ")")
    return(NULL)
  }
  
  resretval <- fromJSON(content(res, as = "text", encoding = "UTF-8"))
  path <- resretval$path
  if (is.null(path) || length(path) == 0) {
    return(NULL)
  }
  
  # path-kolonner: 1 = tid, 2 = lat, 3 = lng, 4 = højde, 5 = kurs, 6 = på jorden
  data.frame(
    icao24    = or_na(resretval$icao24),
    callsign  = or_na(resretval$callsign),
    startTime = or_na(resretval$startTime),
    endTime   = or_na(resretval$endTime),
    time      = path[, 1],
    lat       = path[, 2],
    lng       = path[, 3],
    alt       = path[, 4],
    crs       = path[, 5],
    grd       = path[, 6]
  ) |>
    mutate(across(c(startTime, endTime, time, lat, lng, alt, crs), as.numeric))
}

#===============================================================================
# Kurshåndtering (udpakkede grader over 0/360)
#===============================================================================

# Tilføjer dcrs (-180 til +180) og crs_unw (samlet udpakket kurs)
tilfoej_kursaendring <- function(df) {
  df <- df |> filter(!is.na(crs))
  if (nrow(df) < 2) return(df)
  
  kurs_diff <- diff(df$crs)
  kurs_diff[kurs_diff >  180] <- kurs_diff[kurs_diff >  180] - 360 # Fx  358 -> -2 grader
  kurs_diff[kurs_diff < -180] <- kurs_diff[kurs_diff < -180] + 360 # Fx -358 -> +2 grader
  
  df |>
    mutate(
      dcrs    = c(0, kurs_diff),
      crs_unw = crs[1] + cumsum(dcrs)
    )
}

# Samler kurs-statistik for ét fly i én række (bruges i Opgave 3.3)
beregn_kurs_stats <- function(df) {
  df <- tilfoej_kursaendring(df)
  
  data.frame(
    icao24     = df$icao24[1],
    callsign   = trimws(df$callsign[1]),
    n_points   = nrow(df),
    sd_crs     = sd(df$crs, na.rm = TRUE),
    sd_crs_unw = sd(df$crs_unw, na.rm = TRUE),
    sd_dcrs    = sd(df$dcrs, na.rm = TRUE),
    turns      = sum(df$dcrs, na.rm = TRUE) / 360
  )
}

#===============================================================================
# De tre detektionsmetoder (bruges i Opgave 3.4 og 3.5)
#===============================================================================

# Metode 1 (sdcourse): Standardafvigelse af den udpakkede kurs
beregn_sd_kurs <- function(df) {
  df <- tilfoej_kursaendring(df)
  sd(df$crs_unw, na.rm = TRUE)
}

# Metode 2 (lmres): Forklaringsgrad (R^2) for en ret linje gennem ruten (lat ~ lng)
beregn_lm_r2 <- function(df) {
  if (nrow(df) < 3) return(NA_real_)
  r2 <- summary(lm(lat ~ lng, data = df))$r.squared
  
  # Hvis lat eller lng aldrig ændrer sig, giver R^2 NaN (helt ret linje -> 1)
  if (is.na(r2)) r2 <- 1
  return(r2)
}

# Metode 3 (myOwnAlg): Største samlede drej (i grader) inden for X minutter
beregn_max_drej <- function(df, window_min = 20) {
  df <- tilfoej_kursaendring(df)
  if (nrow(df) < 3) return(0)
  
  bedste_drej <- 0
  for (i in seq_len(nrow(df))) {
    start_tid <- df$time[i]
    i_vinduet <- df$time >= start_tid & df$time <= start_tid + window_min * 60
    drej <- max(df$crs_unw[i_vinduet]) - min(df$crs_unw[i_vinduet])
    
    if (drej > bedste_drej) {
      bedste_drej <- drej
    }
  }
  return(bedste_drej)
}

# Beregner alle tre metoder for ét track og returnerer én række
maal_track <- function(df, window_min = 20) {
  data.frame(
    icao     = df$icao24[1],
    callsign = trimws(df$callsign[1]),
    sd_unw   = beregn_sd_kurs(df),
    r2       = beregn_lm_r2(df),
    maxturn  = beregn_max_drej(df, window_min)
  )
}

#===============================================================================
# Kortvisualisering
#===============================================================================

vis_kort <- function(df) {
  leaflet(df) |>
    addTiles() |>
    addPolylines(lat = ~lat, lng = ~lng)
}