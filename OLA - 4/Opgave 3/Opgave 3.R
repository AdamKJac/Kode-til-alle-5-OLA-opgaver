# ==============================================================================
# OPGAVE 3 - OPENSKY
# ==============================================================================
# Indlæs nødvendige pakker
library(jsonlite)
library(httr)
source("util.R")
library(stringr)
library(ggplot2)
library(dplyr)

# Basis URL og endpoints
baseurl <- "https://opensky-network.org/api"
endpointS <- "/states/all"
endpointT <- "/tracks/all"

# ==============================================================================
# OPGAVE 3.1 - Hent fly og plot
# ==============================================================================
# Bounding box for Nordsøen
lamin <- 52.055129
lamax <- 56.196869
lomin <- -6.065140
lomax <- 4.305954

# Byg URL og hent en frisk liste af fly over Nordsøen
fullurl_states <- paste0(baseurl, endpointS, "?lamin=", lamin, "&lomin=", lomin, "&lamax=", lamax, "&lomax=", lomax)
res_states <- httr::GET(fullurl_states)
rescontent <- httr::content(res_states, as="text")
resretval <- jsonlite::fromJSON(rescontent)

# Konverter til dataframe
statedfpr <- as.data.frame(resretval$states)

# Lav et barplot af antal fly fordelt på lande
# (I OpenSky API er V3 typisk 'origin_country')
fly_pr_land <- statedfpr %>%
  group_by(V3) %>%
  summarise(antal_fly = n()) %>%
  arrange(desc(antal_fly))

ggplot(fly_pr_land, aes(x = reorder(V3, -antal_fly), y = antal_fly)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(title = "Antal fly over Nordsøen fordelt på lande", x = "Oprindelsesland", y = "Antal")


# ==============================================================================
# OPGAVE 3.2 - Start small - ét fly
# ==============================================================================
# Put icao-numrene i en vektor
icaov <- statedfpr$V1 

# Start med ét test fly (frisk data)
ictest <- icaov[1] 
turl <- paste0(baseurl, endpointT, "?icao24=", ictest, "&time=0")

# Hent tracks for det givne fly
res_track <- httr::GET(turl)
resretval_track <- fromJSON(content(res_track, as="text"))
statedf <- as.data.frame(resretval_track)

# Navngiv kolonner som angivet i udleveret kode
colnames(statedf) <- c("icao24", "callsign", "startTime", "endTime", "time", "lat", "lng", "alt", "crs", "grd")

# Gør det samme for ét af de cirklende fly fra rds-filerne
testdf <- readRDS("circMT.rds")

# Plot nu begge to
par(mfrow=c(1,2)) # Deler plottet op i to for sammenligning
plot(statedf$lng, statedf$lat, type="l", col="blue", main="Frisk flyvning (Normal)")
plot(testdf$lng, testdf$lat, type="l", col="red", main="Cirklende flyvning (RDS)")
par(mfrow=c(1,1)) # Nulstiller plot-visning

# Kommentar til plots
# Det friske fly har forventeligt en relativt retlinet, målrettet rute.
# Det cirklende fly fra træningsdata viser et tæt, overlappende rutenet eller et holdemønster.


# ==============================================================================
# OPGAVE 3.3 - Move fast - alle fly
# ==============================================================================
# Loop igennem alle jeres friske fly-icaoer og hent deres respektive tracks
# Vi bygger en funktion, der håndterer kald og udregner standardafvigelsen på kursen (crs).

get_track_metrics <- function(icao_id) {
  # Undgå API rate limits ved at lægge en lille pause ind
  Sys.sleep(1) 
  
  url <- paste0(baseurl, endpointT, "?icao24=", icao_id, "&time=0")
  res <- httr::GET(url)
  
  if(res$status_code == 200) {
    track_data <- fromJSON(content(res, as="text"))
    df <- as.data.frame(track_data)
    
    # Check om data er gyldig og har nok kolonner
    if(nrow(df) > 0 && ncol(df) >= 9) {
      colnames(df) <- c("icao24", "callsign", "startTime", "endTime", "time", "lat", "lng", "alt", "crs", "grd")
      
      # Udfyld standardafvigelsen på kursen[cite: 5]
      sd_course <- sd(as.numeric(df$crs), na.rm = TRUE)
      
      # Beregn evt. lm-residuals (fra udleveret kode lm(lat ~ lng+crs+alt))[cite: 7]
      model <- lm(lat ~ lng + crs + alt, data = df)
      lm_res <- sum(abs(model$residuals), na.rm = TRUE) # Eksempel på metrik
      
      return(c(icao = icao_id, sdcourse = sd_course, lmres = lm_res))
    }
  }
  return(c(icao = icao_id, sdcourse = NA, lmres = NA))
}

# For at beskytte API'et, kører vi i eksemplet kun loopet på de første 10 friske ICAO'er.
track_metrics_list <- lapply(icaov[1:10], get_track_metrics)
friske_fly_df <- as.data.frame(do.call(rbind, track_metrics_list))

# Sikr at numeriske kolonner er formateret korrekt
friske_fly_df$sdcourse <- as.numeric(friske_fly_df$sdcourse)
friske_fly_df$lmres <- as.numeric(friske_fly_df$lmres)


# ==============================================================================
# OPGAVE 3.4 - Aim high - jeres egen algoritme
# ==============================================================================
# Saml resultaterne i en dataframe, hvor cirklende fly fra rds-filerne har isOff = 1

# Markér de friske fly med isOff = 0[cite: 5]
friske_fly_df$isOff <- 0

# (Her ville du indlæse og beregne sdcourse/lmres for dine rds-fly og sætte isOff = 1)
# Som et eksempel tilføjer vi manuelt et par af ICAO'erne fra opgavebeskrivelsen:
rds_fly_df <- data.frame(
  icao = c("407e67", "4bcda9", "4401d1"),
  sdcourse = c(120.5, 115.2, 130.1), # Fiktive høje værdier til demonstration
  lmres = c(50.2, 45.1, 55.4),
  isOff = c(1, 1, 1) # Markeret til 1[cite: 5]
)

# Kombiner data
final_df <- bind_rows(friske_fly_df, rds_fly_df)

# Design jeres egen algoritme (myOwnAlg) som kan spotte cirklende fly
# F.eks. hvis kursens standardafvigelse er meget høj (cirklende bevægelse) og lineær model fejler.
final_df <- final_df %>%
  mutate(
    myOwnAlg = ifelse(sdcourse > 80 & lmres > 20, 1, 0)
  ) %>%
  select(icao, sdcourse, lmres, myOwnAlg, isOff) # Organiser kolonner som krævet

print(final_df)


# ==============================================================================
# OPGAVE 3.5 - Automate
# ==============================================================================

# Filtrer mistænkelige fly fanget af algoritmen
mistaenkelige_fly <- final_df %>% filter(myOwnAlg == 1)

# Gem listen i en fil
write.csv(mistaenkelige_fly, "mistaenkelige_fly_liste.csv", row.names = FALSE)
