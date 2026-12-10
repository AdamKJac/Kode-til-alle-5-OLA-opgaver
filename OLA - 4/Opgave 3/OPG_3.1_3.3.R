library(dplyr)
library(ggplot2)

source("util.R")       # getToken()
source("functions.R")  # hent_states(), hent_track(), beregn_kurs_stats(), vis_kort()

circfolder <- "."

#===============================================================================
# OPGAVE 3.1: Hent fly over Nordsøen og plot fordeling pr. registreringsland
#===============================================================================

box_nordsoeen <- c(
  lamin = 52.055129, lamax = 56.196869,
  lomin = -6.065140, lomax = 4.305954
)

token   <- getToken()
statedf <- hent_states(box_nordsoeen, token)
icaov   <- statedf$icao24

message("Antal fly over Nordsøen lige nu: ", length(icaov))

# Optæl antal fly pr. registreringsland (største først)
lande_oversigt <- statedf |>
  count(origin_country, sort = TRUE, name = "Antal_fly")

print(lande_oversigt)

# Søjlediagram med antal angivet over de 5 største lande
lande_oversigt |>
  mutate(label_top5 = ifelse(row_number() <= 5, Antal_fly, "")) |>
  ggplot(aes(x = reorder(origin_country, -Antal_fly), y = Antal_fly)) +
  geom_col(fill = "steelblue", alpha = 0.9) +
  geom_text(aes(label = label_top5), vjust = -0.4, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title   = "Størstedelen af fly over Nordsøen er fra de britiske øer",
    x       = NULL,
    y       = "Antal fly",
    caption = "Kilde: Data hentet fra OpenSky API, behandlet af os"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
    panel.grid.major.x = element_blank()
  )

#===============================================================================
# OPGAVE 3.2: Start small — ét normalt fly vs. ét cirklende fly
#===============================================================================

# Find det første fly i icaov, der har et aktivt track hos OpenSky
normaldf <- NULL
for (icao in icaov) {
  normaldf <- hent_track(icao, token)
  if (!is.null(normaldf)) break
}

circdf <- readRDS(file.path(circfolder, "circjet.rds"))

# Omregn unix-tid til minutter siden første måling
normaldf <- normaldf |> mutate(minutes = (time - time[1]) / 60)
circdf   <- circdf   |> mutate(minutes = (time - time[1]) / 60)

# 2x2 plot: rute (øverst) og kurs over tid (nederst)
par(mfrow = c(2, 2))
plot(normaldf$lng, normaldf$lat, type = "l",
     main = paste("Normal:", trimws(normaldf$callsign[1])),
     xlab = "Longitude", ylab = "Latitude")
plot(circdf$lng, circdf$lat, type = "l",
     main = paste("Circling:", trimws(circdf$callsign[1])),
     xlab = "Longitude", ylab = "Latitude")
plot(normaldf$minutes, normaldf$crs, type = "l", ylim = c(0, 360),
     main = "Normal: kurs", xlab = "Minutter", ylab = "Kurs (grader)")
plot(circdf$minutes, circdf$crs, type = "l", ylim = c(0, 360),
     main = "Circling: kurs", xlab = "Minutter", ylab = "Kurs (grader)")
par(mfrow = c(1, 1))

# Interaktive kort (vises ét ad gangen i Viewer)
vis_kort(normaldf)
vis_kort(circdf)

#===============================================================================
# OPGAVE 3.3: Move fast — hent tracks for alle fly og sammenlign grupperne
#===============================================================================

token     <- getToken() # Frisk token (udløber efter 30 min)
tracklist <- list()
statlist  <- list()

for (i in seq_along(icaov)) {
  icao <- icaov[i]
  message(i, " af ", length(icaov), ": ", icao)
  
  trackdf <- tryCatch(
    hent_track(icao, token),
    error = function(e) {
      message("  Sprunget over pga. fejl: ", conditionMessage(e))
      NULL
    }
  )
  
  if (!is.null(trackdf) && nrow(trackdf) > 2) {
    trackdf <- tilfoej_kursaendring(trackdf)
    tracklist[[icao]] <- trackdf
    statlist[[icao]]  <- beregn_kurs_stats(trackdf)
  }
  
  Sys.sleep(1)
}

message("Normale fly med gyldigt track: ", length(statlist), " af ", length(icaov))
if (length(statlist) == 0) {
  stop("Ingen tracks hentet — tjek token eller API-grænse.")
}

# Saml statistik for normale fly
normalstats <- bind_rows(statlist) |>
  mutate(type = "normal")

# Indlæs og beregn samme statistik for de udleverede cirklende fly
circfiles <- list.files(path = circfolder, pattern = "^circjet.*\\.rds$", full.names = TRUE)
if (length(circfiles) == 0) {
  stop("Fandt ingen circjet*.rds-filer i: ", normalizePath(circfolder))
}

circlist <- list()
for (fil in circfiles) {
  circlist[[fil]] <- beregn_kurs_stats(readRDS(fil))
}

circstats <- bind_rows(circlist) |>
  mutate(type = "circling")

# Saml begge grupper og sortér efter højeste SD af udpakket kurs
allstats <- bind_rows(normalstats, circstats) |>
  arrange(desc(sd_crs_unw))

print(allstats)

# Gem data så Opgave 3.4 kan køre uden nye API-kald
saveRDS(tracklist, file = "normaltracks.rds")
saveRDS(allstats,  file = "coursestats.rds")

# Boxplot der sammenligner standardafvigelsen af udpakket kurs
ggplot(allstats, aes(x = type, y = sd_crs_unw, fill = type)) +
  geom_boxplot(alpha = 0.85) +
  scale_fill_manual(values = c("circling" = "tomato", "normal" = "steelblue")) +
  labs(
    title   = "Standardafvigelse af udpakket kurs viser forskel mellem cirklende og normale fly",
    x       = "Flytype",
    y       = "Standardafvigelse (grader)",
    caption = "Kilde: Data hentet fra OpenSky API, behandlet af os"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")