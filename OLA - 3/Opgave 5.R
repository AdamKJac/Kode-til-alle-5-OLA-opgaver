# ==============================================================================
# OPGAVE 5.2 - STORMEN OKTOBER 2023 & NOVEMBER 2022 (DMI'S API)
# ==============================================================================
# 1. INDLÆS NØDVENDIGE PAKKER
library(httr)
library(jsonlite)
library(maps)     # Til Danmarkskort (kør install.packages("maps") hvis den mangler)
library(gifski)   # Til GIF-animationer (kør install.packages("gifski") hvis den mangler)

# ==============================================================================
# 2. INDSTILLINGER OG VARIABLER
# ==============================================================================
base_url     <- "https://opendataapi.dmi.dk/v2/metObs/collections/observation/items"
station_url  <- "https://opendataapi.dmi.dk/v2/metObs/collections/station/items"

# Stationer og farver
stationer    <- c("Århus Lufthavn" = "06070", "Anholt Havn" = "06079")
farver       <- c("Århus Lufthavn" = "#1f5fbf", "Anholt Havn" = "#d1495b")

# Tidsperiode for stormugen i oktober 2023 (UTC til API'et)
start_tid    <- "2023-10-16T00:00:00Z"
slut_tid     <- "2023-10-22T23:59:59Z"

# Selve stormens kulmination i dansk tid (til grå markering og før/under/efter)
storm_start  <- as.POSIXct("2023-10-20 00:00", tz = "Europe/Copenhagen")
storm_slut   <- as.POSIXct("2023-10-22 00:00", tz = "Europe/Copenhagen")

# Faste tekster og grænseværdier
kilde_tekst  <- "Kilde: DMI Frie Data, metObs API (opendataapi.dmi.dk)"
lands_normal <- 6.0    # DMI's landsgennemsnit for oktober (1961-90)
normal_vind  <- lands_normal
normal_tekst <- "Normal oktober (landsgennemsnit)"
storm_graense <- 24.5  # Stormgrænse (Beaufort 10)
storm_tekst   <- "Stormgrænse: 24,5 m/s"

# Sæt til TRUE for at beregne normalvind ud fra 2013-2022 (tager 20 API-kald)
beregn_normal <- TRUE

# ==============================================================================
# 3. HJÆLPEFUNKTIONER TIL API-KALD (DMI)
# ==============================================================================
# Henter én parameter for én station
hent_dmi_data <- function(station_id, param, fra = start_tid, til = slut_tid) {
  query_url <- paste0(base_url,
                      "?stationId=", station_id,
                      "&parameterId=", param,
                      "&datetime=", fra, "/", til,
                      "&limit=10000")
  
  res       <- GET(query_url)
  res_tekst <- content(res, as = "text", encoding = "UTF-8")
  res_df    <- fromJSON(res_tekst)
  
  if (length(res_df$features) == 0) {
    stop("Ingen data fundet for ", station_id, " / ", param)
  }
  
  obs_data <- res_df$features$properties[, c("observed", "value")]
  names(obs_data)[2] <- param
  return(obs_data)
}

# Henter både vindhastighed og vindretning for en liste af stationer
hent_vind_data <- function(station_liste, fra = start_tid, til = slut_tid) {
  samlet_vind <- data.frame()
  
  for (navn in names(station_liste)) {
    hastighed <- hent_dmi_data(station_liste[navn], "wind_speed_past1h", fra, til)
    retning   <- hent_dmi_data(station_liste[navn], "wind_dir_past1h",   fra, til)
    
    station_df <- merge(hastighed, retning, by = "observed")
    station_df$station <- navn
    samlet_vind <- rbind(samlet_vind, station_df)
  }
  
  # Konvertér tid fra UTC til dansk tid og sortér
  samlet_vind$tid <- as.POSIXct(samlet_vind$observed, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  attr(samlet_vind$tid, "tzone") <- "Europe/Copenhagen"
  samlet_vind <- samlet_vind[order(samlet_vind$station, samlet_vind$tid), ]
  
  return(samlet_vind)
}

# Henter data for Århus og Anholt i oktober 2023
alle_data <- hent_vind_data(stationer)

# Beregn evt. oktober-normal ud fra stationernes egne data (2013-2022)
if (beregn_normal) {
  oktober_gns <- c()
  for (navn in names(stationer)) {
    for (aar in 2013:2022) {
      okt <- hent_dmi_data(stationer[navn], "wind_speed_past1h",
                           fra = paste0(aar, "-10-01T00:00:00Z"),
                           til = paste0(aar, "-10-31T23:59:59Z"))
      oktober_gns <- c(oktober_gns, mean(okt$wind_speed_past1h, na.rm = TRUE))
    }
  }
  normal_vind  <- round(mean(oktober_gns), 1)
  normal_tekst <- "Normal oktober (gns. 2013–2022)"
  cat("Beregnet oktober-normal:", normal_vind, "m/s\n")
}

# ==============================================================================
# 4. HJÆLPEFUNKTIONER TIL GRAFER OG VINDRETNING
# ==============================================================================
retnings_navne <- c("N", "NØ", "Ø", "SØ", "S", "SV", "V", "NV")

# Omregner grader til kompasretning
til_kompas <- function(grader) {
  punkter <- c(retnings_navne, "N")
  kompas  <- punkter[round(grader / 45) + 1]
  kompas[which(grader == 0)] <- "Stille"
  factor(kompas, levels = c(retnings_navne, "Stille"))
}

# Opdeler timer i før, under og efter stormen
tilfoej_periode <- function(data) {
  data$periode <- "Før stormen"
  data$periode[data$tid >= storm_start] <- "Under stormen"
  data$periode[data$tid >= storm_slut]  <- "Efter stormen"
  data$periode <- factor(data$periode, levels = c("Før stormen", "Under stormen", "Efter stormen"))
  return(data)
}

# Beregner procentvis fordeling af vindretninger pr. periode
retnings_tabel <- function(data, navn) {
  s <- data[data$station == navn, ]
  pr_periode <- prop.table(table(s$periode, s$kompas), margin = 1) * 100
  hele_ugen  <- prop.table(table(s$kompas)) * 100
  resultat   <- round(rbind(pr_periode, "Hele ugen" = hele_ugen))
  
  if (sum(resultat[, "Stille"]) == 0) resultat <- resultat[, retnings_navne]
  return(resultat)
}

# Tegner vindpile i tommer (så pilene ikke forvrænges af akserne)
tegn_vindpile <- function(tid, hastighed, retning, farve, pil_laengde = 0.2) {
  x_in <- grconvertX(as.numeric(tid), "user", "inches")
  y_in <- grconvertY(hastighed,       "user", "inches")
  
  radianer <- retning * pi / 180
  x_slut   <- x_in - pil_laengde * sin(radianer)
  y_slut   <- y_in - pil_laengde * cos(radianer)
  
  arrows(x0 = tid, y0 = hastighed,
         x1 = grconvertX(x_slut, "inches", "user"),
         y1 = grconvertY(y_slut, "inches", "user"),
         length = 0.06, col = farve, lwd = 1.6)
}

# Tegner selve vindgrafen (kan genbruges i både PNG og GIF)
tegn_vindgraf <- function(data, station_liste, station_farver,
                          normal, normal_label, vis_stormlinje = FALSE,
                          vis_pile = TRUE,
                          skygge_fra = storm_start, skygge_til = storm_slut,
                          skygge_tekst = "Storm", nu_tid = NULL) {
  
  max_y <- ceiling(max(data$wind_speed_past1h, na.rm = TRUE)) + 2
  if (vis_stormlinje) max_y <- max(max_y, storm_graense + 2)
  y_streger <- seq(0, max_y, by = 2)
  
  plot(data$tid, data$wind_speed_past1h, type = "n",
       ylim = c(0, max_y), xaxt = "n", yaxt = "n",
       xlab = "Dato", ylab = "Vindhastighed (m/s)")
  
  axis(2, at = y_streger, las = 1)
  
  foerste_dag <- as.POSIXct(trunc(min(data$tid), "days"))
  sidste_dag  <- as.POSIXct(trunc(max(data$tid), "days"))
  dage <- seq(foerste_dag, sidste_dag, by = "day")
  axis.POSIXct(1, at = dage, format = "%d/%m")
  abline(v = dage, h = y_streger, col = "grey90")
  
  # Grå markering af stormperioden
  rect(skygge_fra, -1, skygge_til, 100, col = "#00000012", border = NA)
  text(skygge_fra, max(data$wind_speed_past1h, na.rm = TRUE) + 1.5,
       skygge_tekst, pos = 4, cex = 0.9, col = "grey30")
  
  # Normalvind og evt. stormgrænse
  abline(h = normal, lty = 3, lwd = 2, col = "grey20")
  if (vis_stormlinje) abline(h = storm_graense, lty = 3, lwd = 2, col = "#bd0026")
  
  # Linjer og pile for hver station
  for (navn in names(station_liste)) {
    s <- data[data$station == navn, ]
    lines(s$tid, s$wind_speed_past1h, col = station_farver[navn], lwd = 2)
    
    if (vis_pile) {
      hver_6_time <- s[as.numeric(format(s$tid, "%H")) %% 6 == 0, ]
      tegn_vindpile(hver_6_time$tid, hver_6_time$wind_speed_past1h,
                    hver_6_time$wind_dir_past1h, farve = station_farver[navn])
    }
  }
  
  # Lodret streg til animationer
  if (!is.null(nu_tid)) abline(v = nu_tid, lwd = 2, col = "black")
  
  # Signaturforklaring
  leg_tekst <- c(names(station_liste), paste0(normal_label, ": ", normal, " m/s"))
  leg_farve <- c(station_farver, "grey20")
  leg_type  <- c(rep(1, length(station_liste)), 3)
  
  if (vis_stormlinje) {
    leg_tekst <- c(leg_tekst, storm_tekst)
    leg_farve <- c(leg_farve, "#bd0026")
    leg_type  <- c(leg_type, 3)
  }
  
  legend("topleft", legend = leg_tekst, col = leg_farve, lty = leg_type, lwd = 2, bty = "n")
}

# Gemmer vindgraf som PNG
gem_vindgraf <- function(data, station_liste, station_farver, titel, filnavn,
                         undertitel = "Timemiddel af vindhastighed. Pilene viser hvor vinden blæser hen (hver 6. time)", ...) {
  png(filnavn, width = 1400, height = 850, res = 130)
  par(mar = c(6, 5, 5, 2))
  tegn_vindgraf(data, station_liste, station_farver, ...)
  title(main = titel, line = 3, cex.main = 1.3)
  mtext(undertitel, side = 3, line = 1.5, cex = 0.9, col = "grey30")
  mtext(kilde_tekst, side = 1, line = 4.5, adj = 1, cex = 0.75, col = "grey40")
  invisible(dev.off())
}

# Gemmer søjlediagram over vindretninger som PNG
gem_retningsgraf <- function(data, station_liste, station_farver, filnavn) {
  png(filnavn, width = 1400, height = 700, res = 130)
  par(mfrow = c(1, length(station_liste)), mar = c(5, 5, 3, 1), oma = c(2, 0, 3, 0))
  
  for (navn in names(station_liste)) {
    pct <- retnings_tabel(data, navn)
    pct <- pct[c("Før stormen", "Under stormen", "Efter stormen"), ]
    soejle_farver <- c("grey80", station_farver[navn], "grey45")
    
    barplot(pct, beside = TRUE, col = soejle_farver, border = NA,
            ylim = c(0, 100), las = 1,
            ylab = "Andel af timerne (%)", xlab = "Vinden kom fra", main = navn)
    legend("topright", legend = rownames(pct), fill = soejle_farver, border = NA, bty = "n")
  }
  
  mtext("Hvor kom vinden fra før, under og efter stormen?", side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)
  mtext(kilde_tekst, side = 1, outer = TRUE, line = 0.5, adj = 1, cex = 0.75, col = "grey40")
  invisible(dev.off())
}


# ==============================================================================
# GRAF 1: VINDHASTIGHED - ÅRHUS LUFTHAVN VS. ANHOLT HAVN (storm_okt_2023.png)
# ==============================================================================
gem_vindgraf(alle_data, stationer, farver,
             titel        = "Stormen rammer både Århus og Anholt hårdt",
             filnavn      = "storm_okt_2023.png",
             normal       = normal_vind,
             normal_label = normal_tekst)


# ==============================================================================
# GRAF 2: VINDRETNING FØR, UNDER & EFTER - ÅRHUS & ANHOLT (vindretning_aarhus_anholt.png)
# ==============================================================================
alle_data$kompas <- til_kompas(alle_data$wind_dir_past1h)
alle_data        <- tilfoej_periode(alle_data)

for (navn in names(stationer)) {
  cat("\n", navn, "– andel af timerne (%) hvor vinden kom fra hver retning\n")
  print(retnings_tabel(alle_data, navn))
}

gem_retningsgraf(alle_data, stationer, farver, "vindretning_aarhus_anholt.png")

# Udskriv kraftigste time under stormen for hver station
storm_data <- alle_data[alle_data$periode == "Under stormen", ]
for (navn in names(stationer)) {
  s   <- storm_data[storm_data$station == navn, ]
  top <- s[which.max(s$wind_speed_past1h), ]
  cat(navn, ": max", top$wind_speed_past1h, "m/s kl.",
      format(top$tid, "%d/%m %H:%M"), "fra", as.character(top$kompas), "\n")
}


# ==============================================================================
# GRAF 3: TOP 10 HÅRDEST RAMTE STATIONER I DANMARK (hardest_ramt_top10.png)
# ==============================================================================
storm_fra <- "2023-10-19T22:00:00Z"   # 20/10 00:00 dansk tid
storm_til <- "2023-10-21T21:59:59Z"   # 21/10 23:59 dansk tid
dk_boks   <- "7,54,16,58"             # Koordinatboks omkring Danmark

# Hent alle stationers vindhastighed under stormen
url_alle <- paste0(base_url, "?parameterId=wind_speed_past1h&datetime=",
                   storm_fra, "/", storm_til, "&bbox=", dk_boks, "&limit=10000")
storm_alle <- fromJSON(content(GET(url_alle), as = "text", encoding = "UTF-8"))$features$properties

max_vind <- aggregate(value ~ stationId, data = storm_alle, FUN = max)
names(max_vind)[2] <- "max_vind"

# Hent stationsnavne
url_info <- paste0(station_url, "?bbox=", dk_boks, "&datetime=2023-10-20T00:00:00Z&limit=10000")
station_info <- fromJSON(content(GET(url_info), as = "text", encoding = "UTF-8"))$features$properties[, c("stationId", "name")]
station_info <- station_info[!duplicated(station_info$stationId), ]

rangliste <- merge(max_vind, station_info, by = "stationId")
rangliste <- rangliste[order(rangliste$max_vind, decreasing = TRUE), ]
top10     <- head(rangliste, 10)
print(top10)

png("hardest_ramt_top10.png", width = 1400, height = 850, res = 130)
par(mar = c(6, 12, 5, 2))
barplot(rev(top10$max_vind), names.arg = rev(top10$name),
        horiz = TRUE, las = 1, col = "#7b3294", border = NA,
        xlim = c(0, ceiling(max(top10$max_vind)) + 2),
        xlab = "Højeste timemiddel af vindhastighed (m/s)")
abline(v = lands_normal, lty = 3, lwd = 2, col = "grey20")
title(main = "Hvor ramte stormen hårdest? 20.–21. oktober 2023", line = 3, cex.main = 1.3)
mtext("De 10 stationer med den højeste timemiddelvind. Prikket linje = normal oktober (6 m/s)",
      side = 3, line = 1.5, cex = 0.9, col = "grey30")
mtext(kilde_tekst, side = 1, line = 4.5, adj = 1, cex = 0.75, col = "grey40")
invisible(dev.off())


# ==============================================================================
# GRAF 4: DE 2 HÅRDEST RAMTE STATIONER (storm_hardest_ramt.png & vindretning_hardest_ramt.png)
# ==============================================================================
haarde_stationer <- setNames(rangliste$stationId[1:2], rangliste$name[1:2])
haarde_farver    <- setNames(c("#7b3294", "#e08214"), names(haarde_stationer))

haarde_data <- hent_vind_data(haarde_stationer)

gem_vindgraf(haarde_data, haarde_stationer, haarde_farver,
             titel        = paste("Hårdest ramt:", paste(names(haarde_stationer), collapse = " og ")),
             filnavn      = "storm_hardest_ramt.png",
             normal       = lands_normal,
             normal_label = "Normal oktober (landsgennemsnit)")

haarde_data$kompas <- til_kompas(haarde_data$wind_dir_past1h)
haarde_data        <- tilfoej_periode(haarde_data)

gem_retningsgraf(haarde_data, haarde_stationer, haarde_farver, "vindretning_hardest_ramt.png")


# ==============================================================================
# GRAF 5: KEGNÆS FYR VS. GNS. AF 3 STATIONER (storm_kegnaes_vs_gns.png & vindretning_kegnaes_vs_gns.png)
# ==============================================================================
kegnaes     <- c("Kegnæs Fyr" = "06119")
gruppe_ids  <- c("Gniben" = "06169", "Røsnæs Fyr" = "06159", "Drogden Fyr" = "06183")
gruppe_navn <- "Gns. Gniben, Røsnæs & Drogden"
fokus_ids   <- c(kegnaes, gruppe_ids)  # Bruges også i animationen (ANIMATION 1)

# Cirkulært gennemsnit til vindretninger (så 350° og 10° giver 360°/Nord og ikke 180°/Syd)
cirkulaert_gns <- function(grader) {
  rad <- grader * pi / 180
  gns <- atan2(mean(sin(rad)), mean(cos(rad))) * 180 / pi
  if (gns <= 0) gns <- gns + 360
  return(gns)
}

gruppe_data <- hent_vind_data(gruppe_ids)
gns_hast    <- aggregate(wind_speed_past1h ~ observed, data = gruppe_data, FUN = mean)
ikke_stille <- gruppe_data[which(gruppe_data$wind_dir_past1h > 0), ]
gns_retn    <- aggregate(wind_dir_past1h ~ observed, data = ikke_stille, FUN = cirkulaert_gns)

gns_data <- merge(gns_hast, gns_retn, by = "observed")
gns_data$station <- gruppe_navn
gns_data$tid     <- as.POSIXct(gns_data$observed, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
attr(gns_data$tid, "tzone") <- "Europe/Copenhagen"

kegnaes_data <- hent_vind_data(kegnaes)
kolonner     <- c("observed", "wind_speed_past1h", "wind_dir_past1h", "station", "tid")
sammenlign_data <- rbind(kegnaes_data[, kolonner], gns_data[, kolonner])
sammenlign_data <- sammenlign_data[order(sammenlign_data$station, sammenlign_data$tid), ]

sammenlign_stationer <- setNames(c("06119", "gns"), c("Kegnæs Fyr", gruppe_navn))
sammenlign_farver    <- setNames(c("#7b3294", "#1b9e77"), names(sammenlign_stationer))

gem_vindgraf(sammenlign_data, sammenlign_stationer, sammenlign_farver,
             titel          = "Kegnæs Fyr sammenlignet med tre andre hårdt ramte stationer",
             filnavn        = "storm_kegnaes_vs_gns.png",
             normal         = lands_normal,
             normal_label   = "Normal oktober (landsgennemsnit)",
             vis_stormlinje = TRUE)

sammenlign_data$kompas <- til_kompas(sammenlign_data$wind_dir_past1h)
sammenlign_data        <- tilfoej_periode(sammenlign_data)

gem_retningsgraf(sammenlign_data, sammenlign_stationer, sammenlign_farver, "vindretning_kegnaes_vs_gns.png")


# ==============================================================================
# KORT-DATA OG HJÆLPEFUNKTIONER (TIL KORT 1, KORT 2 OG ANIMATION 1)
# ==============================================================================
hent_alle_stationer_kort <- function(param, fra, til) {
  url <- paste0(base_url, "?parameterId=", param, "&datetime=", fra, "/", til,
                "&bbox=", dk_boks, "&limit=20000")
  res <- fromJSON(content(GET(url), as = "text", encoding = "UTF-8"))
  
  koord <- res$features$geometry$coordinates
  if (is.list(koord)) koord <- do.call(rbind, koord)
  
  df <- data.frame(stationId = res$features$properties$stationId,
                   observed  = res$features$properties$observed,
                   lon       = koord[, 1],
                   lat       = koord[, 2],
                   value     = res$features$properties$value)
  names(df)[5] <- param
  return(df)
}

kort_hast <- hent_alle_stationer_kort("wind_speed_past1h", storm_fra, storm_til)
kort_retn <- hent_alle_stationer_kort("wind_dir_past1h",   storm_fra, storm_til)

kort_data <- merge(kort_hast, kort_retn[, c("stationId", "observed", "wind_dir_past1h")],
                   by = c("stationId", "observed"))
kort_data$tid <- as.POSIXct(kort_data$observed, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
attr(kort_data$tid, "tzone") <- "Europe/Copenhagen"
kort_data <- merge(kort_data, station_info, by = "stationId")

# Beaufort-farveskala
vind_graenser <- c(0, 8.0, 10.8, 13.9, 17.2, 20.8, 24.5, Inf)
vind_labels   <- c("Under 8 m/s (op til jævn vind)", "8,0–10,7  Frisk vind",
                   "10,8–13,8  Hård vind", "13,9–17,1  Stiv kuling",
                   "17,2–20,7  Hård kuling", "20,8–24,4  Stormende kuling", "24,5+  Storm")
vind_farver   <- c("#d9d9d9", "#fed976", "#feb24c", "#fd8d3c", "#f03b20", "#bd0026", "#67000d")

hastighed_farve <- function(hast) {
  vind_farver[cut(hast, breaks = vind_graenser, right = FALSE, labels = FALSE)]
}

tegn_dk_kort <- function(mar = c(0.5, 0.5, 2, 0.5)) {
  map("world", xlim = c(7.9, 15.3), ylim = c(54.5, 57.85), fill = TRUE,
      col = "grey95", border = "grey75", bg = "#e3eef7", mar = mar)
  map("world", regions = "Denmark", fill = TRUE, col = "grey85", border = "grey50", add = TRUE)
}

tegn_kort_pile <- function(lon, lat, hast, retn, tommer_pr_ms = 0.012, farve = "grey20", lwd = 1.3) {
  ok <- !is.na(hast) & !is.na(retn) & retn > 0
  lon <- lon[ok]; lat <- lat[ok]; hast <- hast[ok]; retn <- retn[ok]
  
  x_in <- grconvertX(lon, "user", "inches")
  y_in <- grconvertY(lat, "user", "inches")
  
  pil_laengde <- hast * tommer_pr_ms
  rad <- retn * pi / 180
  arrows(lon, lat,
         grconvertX(x_in - pil_laengde * sin(rad), "inches", "user"),
         grconvertY(y_in - pil_laengde * cos(rad), "inches", "user"),
         length = 0.04, lwd = lwd, col = farve)
}

tegn_stormkort <- function(oejeblik, punkt_str = 1.4, tommer_pr_ms = 0.012,
                           mar = c(0.5, 0.5, 2, 0.5), fokus = NULL) {
  tegn_dk_kort(mar = mar)
  
  if (is.null(fokus)) {
    tegn_kort_pile(oejeblik$lon, oejeblik$lat, oejeblik$wind_speed_past1h, oejeblik$wind_dir_past1h, tommer_pr_ms)
    points(oejeblik$lon, oejeblik$lat, pch = 21, cex = punkt_str,
           bg = hastighed_farve(oejeblik$wind_speed_past1h), col = "grey20")
  } else {
    i_fokus <- oejeblik$stationId %in% fokus
    andre   <- oejeblik[!i_fokus, ]
    hoved   <- oejeblik[i_fokus, ]
    
    tegn_kort_pile(andre$lon, andre$lat, andre$wind_speed_past1h, andre$wind_dir_past1h, tommer_pr_ms, "grey65", 1)
    points(andre$lon, andre$lat, pch = 21, cex = punkt_str * 0.7,
           bg = adjustcolor(hastighed_farve(andre$wind_speed_past1h), alpha.f = 0.4), col = "grey60")
    
    tegn_kort_pile(hoved$lon, hoved$lat, hoved$wind_speed_past1h, hoved$wind_dir_past1h, tommer_pr_ms, "black", 2)
    points(hoved$lon, hoved$lat, pch = 21, cex = punkt_str * 1.4,
           bg = hastighed_farve(hoved$wind_speed_past1h), col = "black", lwd = 2.5)
    text(hoved$lon, hoved$lat, hoved$name, pos = 4, offset = 0.9, cex = 0.8, font = 2)
  }
}

vind_signatur <- function(pos = "topright", tekst_str = 0.75) {
  legend(pos, legend = vind_labels, pch = 21, pt.bg = vind_farver,
         col = "grey20", pt.cex = 1.5, cex = tekst_str,
         title = "Timemiddelvind", bg = "white", box.col = "grey70")
}


# ==============================================================================
# KORT 1: STORMENS HØJDEPUNKT PR. STATION + STORMFLOD (stormkort_hoejdepunkt.png)
# ==============================================================================
hoejdepunkt <- kort_data[order(kort_data$wind_speed_past1h, decreasing = TRUE), ]
hoejdepunkt <- hoejdepunkt[!duplicated(hoejdepunkt$stationId), ]
top5_kort   <- head(hoejdepunkt, 5)

# Stormflodsdata (DMI)
stormflod <- data.frame(by   = c("Aabenraa", "Sønderborg", "Gedser"),
                        lon  = c(9.42, 9.79, 11.93),
                        lat  = c(55.04, 54.91, 54.57),
                        vand = c(2.16, 2.10, 1.89))

png("stormkort_hoejdepunkt.png", width = 1400, height = 1100, res = 130)
tegn_stormkort(hoejdepunkt, punkt_str = 1.8, tommer_pr_ms = 0.018, mar = c(2.5, 0.5, 4, 0.5))

text(top5_kort$lon, top5_kort$lat,
     paste0(top5_kort$name, " ", round(top5_kort$wind_speed_past1h, 1), " m/s"),
     pos = 4, offset = 0.8, cex = 0.75, font = 2)

points(stormflod$lon, stormflod$lat, pch = 24, cex = 1.6, bg = "#2c7fb8", col = "white")
text(stormflod$lon + c(0, -0.25, 0), stormflod$lat,
     paste0(stormflod$by, " +", stormflod$vand, " m"),
     pos = c(3, 1, 1), offset = 0.7, cex = 0.7, font = 2, col = "#2c7fb8")

vind_signatur("topright")
legend("bottomleft",
       legend = c("Vinden blæser hen (længere pil = mere vind)", "Stormflod: vandstand over normal"),
       pch = c(NA, 24), lty = c(1, NA), col = c("grey20", "white"),
       pt.bg = c(NA, "#2c7fb8"), pt.cex = 1.4, cex = 0.75, bg = "white", box.col = "grey70")

mtext("Stormens højdepunkt: højeste timemiddelvind på hver station, 20.–21. oktober 2023",
      side = 3, line = 2, font = 2, cex = 1.15)
mtext("Pilen viser vindretningen i stationens kraftigste time", side = 3, line = 0.7, cex = 0.9, col = "grey30")
mtext(paste(kilde_tekst, "· Stormflod: DMI (oktober 2023)"), side = 1, line = 1, adj = 1, cex = 0.7, col = "grey40")
invisible(dev.off())


# ==============================================================================
# KORT 2: STORMENS UDVIKLING HVER 6. TIME (stormkort_udvikling.png)
# ==============================================================================
kort_tider <- seq(storm_start, by = "6 hours", length.out = 8)

png("stormkort_udvikling.png", width = 1800, height = 1150, res = 130)
layout(rbind(1:4, 5:8, rep(9, 4)), heights = c(1, 1, 0.25))
par(oma = c(1.5, 0, 3, 0))

for (i in seq_along(kort_tider)) {
  oejeblik <- kort_data[kort_data$tid == kort_tider[i], ]
  tegn_stormkort(oejeblik, punkt_str = 1.1, mar = c(0.3, 0.3, 1.6, 0.3))
  mtext(format(kort_tider[i], "%d/%m kl. %H:%M"), side = 3, line = 0.3, font = 2, cex = 0.85)
}

par(mar = c(0, 0, 0, 0))
plot.new()
legend("center", legend = vind_labels, pch = 21, pt.bg = vind_farver,
       col = "grey20", pt.cex = 1.6, cex = 0.85, ncol = 4, bty = "n",
       title = "Timemiddelvind · pilene viser hvor vinden blæser hen")

mtext("Stormens udvikling hver 6. time, 20.–21. oktober 2023", side = 3, outer = TRUE, line = 1, font = 2, cex = 1.2)
mtext(kilde_tekst, side = 1, outer = TRUE, line = 0.3, adj = 1, cex = 0.7, col = "grey40")
invisible(dev.off())


# ==============================================================================
# ANIMATION 1: STORMKORT TIME FOR TIME (stormkort_animation.gif)
# ==============================================================================
lav_gif <- TRUE

if (lav_gif) {
  alle_timer <- sort(unique(kort_data$tid))
  
  save_gif({
    for (i in seq_along(alle_timer)) {
      oejeblik <- kort_data[kort_data$tid == alle_timer[i], ]
      tegn_stormkort(oejeblik, punkt_str = 1.6, tommer_pr_ms = 0.016,
                     mar = c(0.5, 0.5, 2.5, 0.5), fokus = fokus_ids)
      mtext(paste("Stormen", format(alle_timer[i], "%d/%m kl. %H:%M")), side = 3, line = 0.8, font = 2, cex = 1.2)
      vind_signatur("topright")
      legend("bottomleft", legend = c("Stationer i fokus", "Øvrige stationer"),
             pch = 21, pt.cex = c(2.2, 1.1), pt.lwd = c(2.5, 1),
             col = c("black", "grey60"), pt.bg = "white", cex = 0.8, bg = "white", box.col = "grey70")
    }
  }, gif_file = "stormkort_animation.gif", width = 1000, height = 800, res = 110, delay = 0.3)
}


# ==============================================================================
# GRAF 6: NOVEMBER 2022 - VINDHASTIGHED UDEN PILE (storm_nov_2022.png)
# ==============================================================================
nov_fra       <- "2022-11-14T00:00:00Z"
nov_til       <- "2022-11-21T23:59:59Z"
nov_normal    <- 6.5
nov_norm_txt  <- "Normal november (landsgennemsnit)"

nov_data <- hent_vind_data(stationer, fra = nov_fra, til = nov_til)

# Find kraftigste time automatisk (±12 timer)
peak_tid        <- nov_data$tid[which.max(nov_data$wind_speed_past1h)]
nov_skygge_fra  <- peak_tid - 12 * 3600
nov_skygge_til  <- peak_tid + 12 * 3600

cat("Kraftigste time nov 2022:", max(nov_data$wind_speed_past1h, na.rm = TRUE),
    "m/s kl.", format(peak_tid, "%d/%m %H:%M"), "\n")

gem_vindgraf(nov_data, stationer, farver,
             titel        = "Blæsten i november 2022 ved Århus og Anholt",
             undertitel   = "Timemiddel af vindhastighed. Vindretningen vises i kompas-animationen",
             filnavn      = "storm_nov_2022.png",
             normal       = nov_normal,
             normal_label = nov_norm_txt,
             vis_pile     = FALSE,
             skygge_fra   = nov_skygge_fra,
             skygge_til   = nov_skygge_til,
             skygge_tekst = "Kraftigste vind (±12 timer)")


# ==============================================================================
# GRAF 7 & ANIMATION 2: NOVEMBER 2022 - GRAF + KOMPAS (kompas_nov_2022_peak.png & kompas_nov_2022.gif)
# ==============================================================================
kompas_max <- ceiling(max(nov_data$wind_speed_past1h, na.rm = TRUE) / 5) * 5

tegn_kompas <- function(data, navn, farve, nu_tid, hale_timer = 12) {
  s <- data[data$station == navn & data$tid <= nu_tid & data$tid > nu_tid - hale_timer * 3600, ]
  s <- s[which(s$wind_dir_past1h > 0), ]
  
  par(mar = c(2, 1, 2.5, 1))
  plot.new()
  plot.window(xlim = c(-1.3, 1.3), ylim = c(-1.3, 1.3), asp = 1)
  
  # Hastighedsringe for hver 5 m/s
  cirkel <- seq(0, 2 * pi, length.out = 200)
  for (hast in seq(5, kompas_max, by = 5)) {
    r <- hast / kompas_max
    lines(r * cos(cirkel), r * sin(cirkel), col = "grey85")
    text(0, r, paste(hast, "m/s"), cex = 0.6, col = "grey55", pos = 3, offset = 0.1)
  }
  lines(cos(cirkel), sin(cirkel), col = "grey40", lwd = 1.5)
  
  # 8 kompasretninger
  kompas_rad <- seq(0, 315, by = 45) * pi / 180
  segments(0, 0, sin(kompas_rad), cos(kompas_rad), col = "grey90")
  text(1.15 * sin(kompas_rad), 1.15 * cos(kompas_rad), retnings_navne, font = 2, cex = 0.9)
  
  if (nrow(s) > 0) {
    radius <- pmin(s$wind_speed_past1h / kompas_max, 1)
    vinkel <- s$wind_dir_past1h * pi / 180
    x <- radius * sin(vinkel)
    y <- radius * cos(vinkel)
    
    # Hale for de seneste 12 timer
    timer_siden <- as.numeric(difftime(nu_tid, s$tid, units = "hours"))
    styrke      <- 1 - timer_siden / hale_timer
    lines(x, y, col = adjustcolor(farve, alpha.f = 0.3), lwd = 1.5)
    hale_farver <- sapply(styrke, function(st) adjustcolor(farve, alpha.f = 0.1 + 0.6 * st))
    points(x, y, pch = 16, cex = 1.1, col = hale_farver)
    
    # Nuværende time (nål og stor prik)
    nyeste <- nrow(s)
    segments(0, 0, x[nyeste], y[nyeste], col = farve, lwd = 3)
    points(x[nyeste], y[nyeste], pch = 21, cex = 2.3, bg = farve, col = "white", lwd = 2)
    
    mtext(paste0(round(s$wind_speed_past1h[nyeste], 1), " m/s fra ",
                 as.character(til_kompas(s$wind_dir_past1h[nyeste]))),
          side = 1, line = 0.5, font = 2, col = farve)
  }
  mtext(navn, side = 3, line = 0.8, font = 2, cex = 1.1)
}

tegn_nov_billede <- function(nu_tid) {
  layout(matrix(c(1, 1, 2, 3), nrow = 2, byrow = TRUE), heights = c(1, 1.3))
  par(oma = c(1.5, 0, 3, 0))
  par(mar = c(4, 5, 1, 2))
  
  tegn_vindgraf(nov_data, stationer, farver,
                normal = nov_normal, normal_label = nov_norm_txt,
                vis_pile = FALSE, skygge_fra = nov_skygge_fra,
                skygge_til = nov_skygge_til, skygge_tekst = "Kraftigste vind", nu_tid = nu_tid)
  
  for (navn in names(stationer)) {
    tegn_kompas(nov_data, navn, farver[navn], nu_tid)
  }
  
  mtext(paste("Hvor kom vinden fra? November 2022 –", format(nu_tid, "%d/%m kl. %H:%M")),
        side = 3, outer = TRUE, line = 1, font = 2, cex = 1.2)
  mtext("Prikken viser hvor vinden kommer fra; jo længere ude, jo mere vind. Halen viser de sidste 12 timer",
        side = 1, outer = TRUE, line = 0.3, adj = 0, cex = 0.7, col = "grey30")
  mtext(kilde_tekst, side = 1, outer = TRUE, line = 0.3, adj = 1, cex = 0.7, col = "grey40")
}

# Stillbillede af den kraftigste time (til rapporten)
png("kompas_nov_2022_peak.png", width = 1200, height = 1000, res = 120)
tegn_nov_billede(peak_tid)
invisible(dev.off())

# GIF-animation (ét billede hver 2. time)
if (lav_gif) {
  alle_nov_tider <- sort(unique(nov_data$tid))
  billede_tider  <- alle_nov_tider[seq(1, length(alle_nov_tider), by = 2)]
  
  save_gif({
    for (i in seq_along(billede_tider)) {
      tegn_nov_billede(billede_tider[i])
    }
  }, gif_file = "kompas_nov_2022.gif", width = 1200, height = 1000, res = 120, delay = 0.15)
}