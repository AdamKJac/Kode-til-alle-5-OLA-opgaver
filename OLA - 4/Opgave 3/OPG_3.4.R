library(dplyr)

source("functions.R") # maal_track(), vis_kort()

#===============================================================================
# Indstillinger og tærskelværdier
#===============================================================================

circfolder <- "."

sd_limit   <- 120 # sdcourse: flag hvis SD af udpakket kurs > 120 grader
r2_limit   <- 0.8 # lmres:    flag hvis R^2 af ret linje < 0,8
turn_limit <- 300 # myOwnAlg: flag hvis største drej >= 300 grader ...
window_min <- 20  # ... inden for 20 minutter

#===============================================================================
# Indlæser de gemte tracks (normale + cirklende)
#===============================================================================

normaltracks <- readRDS("normaltracks.rds")

circfiles  <- list.files(path = circfolder, pattern = "^circjet.*\\.rds$", full.names = TRUE)
circtracks <- list()
for (fil in circfiles) {
  circtracks[[fil]] <- readRDS(fil)
}

message("Normale tracks: ", length(normaltracks), " | Cirklende tracks: ", length(circtracks))

#===============================================================================
# Beregner alle tre nøgletal for hvert track
#===============================================================================

normal_maal <- list()
for (navn in names(normaltracks)) {
  normal_maal[[navn]] <- maal_track(normaltracks[[navn]], window_min) |>
    mutate(isOff = 0)
}

circ_maal <- list()
for (navn in names(circtracks)) {
  circ_maal[[navn]] <- maal_track(circtracks[[navn]], window_min) |>
    mutate(isOff = 1)
}

measures <- bind_rows(normal_maal, circ_maal) |>
  arrange(desc(maxturn))

print(head(measures, 15))

#===============================================================================
# Omsætter til 0/1-afgørelser (samme tabelformat som i opgaven)
#===============================================================================

results <- measures |>
  mutate(
    sdcourse = ifelse(sd_unw  >  sd_limit,   1, 0),
    lmres    = ifelse(r2      <  r2_limit,   1, 0),
    myOwnAlg = ifelse(maxturn >= turn_limit, 1, 0)
  ) |>
  select(icao, sdcourse, lmres, myOwnAlg, isOff)

print(head(results, 15))
saveRDS(results, file = "results_3_4.rds")

#===============================================================================
# Evaluering af de tre metoder
#===============================================================================

evaluer_metode <- function(navn, dom, sandhed) {
  data.frame(
    Metode           = navn,
    Fanget_cirklende = sum(dom == 1 & sandhed == 1, na.rm = TRUE),
    Cirklende_i_alt  = sum(sandhed == 1, na.rm = TRUE),
    Falske_alarmer   = sum(dom == 1 & sandhed == 0, na.rm = TRUE),
    Korrekte_i_alt   = sum(dom == sandhed, na.rm = TRUE),
    Fly_i_alt        = length(sandhed)
  )
}

evaluering <- bind_rows(
  evaluer_metode("sdcourse", results$sdcourse, results$isOff),
  evaluer_metode("lmres",    results$lmres,    results$isOff),
  evaluer_metode("myOwnAlg", results$myOwnAlg, results$isOff)
)

print(evaluering)

# Confusion matrix for vores egen algoritme (rækker = dom, kolonner = sandhed)
table(Dom = results$myOwnAlg, Sandhed = results$isOff)

#===============================================================================
# Boxplots med tærskellinjer + tjek falske alarmer på kort
#===============================================================================

par(mfrow = c(1, 3))
boxplot(sd_unw ~ isOff, data = measures, names = c("normal", "circling"),
        main = "sdcourse", ylab = "SD af udpakket kurs (grader)",
        col = c("steelblue", "tomato"))
abline(h = sd_limit, lty = 2)

boxplot(r2 ~ isOff, data = measures, names = c("normal", "circling"),
        main = "lmres", ylab = "R-squared af lat ~ lng",
        col = c("steelblue", "tomato"))
abline(h = r2_limit, lty = 2)

boxplot(maxturn ~ isOff, data = measures, names = c("normal", "circling"),
        main = "myOwnAlg", ylab = paste("Maks. drej på", window_min, "min (grader)"),
        col = c("steelblue", "tomato"))
abline(h = turn_limit, lty = 2)
par(mfrow = c(1, 1))

# Se nærmere på normale fly, som vores algoritme markerer (falske alarmer?)
falske_alarmer <- results |>
  filter(myOwnAlg == 1, isOff == 0) |>
  pull(icao)

print(falske_alarmer)

if (length(falske_alarmer) > 0) {
  vis_kort(normaltracks[[falske_alarmer[1]]])
}