library(dplyr)
library(ggplot2)

# -------------------------------------------------------------------------
# Opgave 3.1: Dynamisk funktion til terningekast
# -------------------------------------------------------------------------
terning_funktion <- function(antal_kast) {
  kast <- sample(1:6, size = antal_kast, replace = TRUE)
  femmere <- sum(kast == 5)
  sandsynlighed <- femmere / antal_kast * 100
  
  # Samler begge resultater i en vektor med tydelige navne
  resultat <- c(Antal_femmere = femmere, Sandsynlighed = sandsynlighed)
  
  return(resultat)
}

# Tester funktionen med 25.000 kast
antal_sandsynlighed <- terning_funktion(25000)
print(antal_sandsynlighed)

# ------------------------------------------------------------------------------
# Visualisering til opgave 3.1
# ------------------------------------------------------------------------------
# Simulerer 25.000 terningekast
antal_kast <- 25000
kast <- sample(1:6, size = antal_kast, replace = TRUE)

# Beregner fordelingen og omregner til procenter
fordeling <- as.data.frame(table(kast)) %>%
  rename(Slag = kast, Antal = Freq) %>%
  mutate(Procent = (Antal / antal_kast) * 100)

# Bygger det visuelle plot
ggplot(fordeling, aes(x = Slag, y = Procent, fill = Slag == "5")) +
  # Tilføjer søjlerne
  geom_col(color = "black", alpha = 0.8) +
  
  # Sætter procenttallene direkte over hver søjle
  geom_text(aes(label = paste0(round(Procent, 1), " %")), vjust = -0.5, size = 4.5) +
  
  # Indtegner den teoretiske sandsynlighed (1 ud af 6) som en stiplet rød linje
  geom_hline(yintercept = 100/6, linetype = "dashed", color = "#C0392B", size = 1) +
  
  # Fremhæver 5'eren (TRUE) og toner de andre slag ned (FALSE)
  scale_fill_manual(values = c("TRUE" = "#2980B9", "FALSE" = "#BDC3C7")) +
  
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 14)
  ) +
  labs(
    title = "Alle 6 sider af terningen har næsten lige stor chance for at blive slået",
    subtitle = "Den røde linje markerer den teoretiske sandsynlighed (16,67 %)",
    x = "Øjne på terningen",
    y = "Andel af samlede slag (%)",
    caption = "Bemærk: 5'eren er fremhævet da vi har fokus på den i opgaven"
  ) +
  # Løfter y-aksen lidt, så procenttallene i toppen ikke bliver skåret af
  scale_y_continuous(limits = c(0, 20))

# -------------------------------------------------------------------------
# Opgave 3.2 & 3.3: Simulation af 6 terninger med proportions-plots
# -------------------------------------------------------------------------
seks_terninger <- function() {
  sum(sample(1:6, size = 6, replace = TRUE))
}

# -------------------------------------------------------------------------
# 10.000 kast
# -------------------------------------------------------------------------
ti_tusind_kast <- replicate(10000, seks_terninger())
prop_ti_tusind <- (table(ti_tusind_kast) / 10000) * 100

# 1. Vi gemmer plottet i 'bp_10k' og hæver y-aksen lidt (ylim) for at gøre plads til teksten
bp_10k <- barplot(prop_ti_tusind, 
                  main = "Sum af 6 terninger (10.000 kast)", 
                  ylab = "Andel af samlede kast (%)", 
                  xlab = "Sum af øjne", 
                  col = "lightblue",
                  ylim = c(0, max(prop_ti_tusind) * 1.15)) # Giver 15 % ekstra luft i toppen

# 2. Finder den højeste værdi
max_val_10k <- max(prop_ti_tusind)

# 3. Sætter teksten på toppen af den højeste søjle
text(x = bp_10k[which.max(prop_ti_tusind)], # Finder den præcise x-position for max-værdien
     y = max_val_10k + 0.5,                 # Løfter teksten en anelse over selve søjlen
     label = paste0(round(max_val_10k, 1), " %"), 
     font = 2)                              # font = 2 gør teksten fed

# -------------------------------------------------------------------------
# 1.000.000 kast
# -------------------------------------------------------------------------
en_million_kast <- replicate(1000000, seks_terninger())
prop_en_million <- (table(en_million_kast) / 1000000) * 100

# Gemmer plottet
bp_1mil <- barplot(prop_en_million, 
                   main = "Sum af 6 terninger (1.000.000 kast)", 
                   ylab = "Andel af samlede kast (%)", 
                   xlab = "Sum af øjne", 
                   col = "lightblue",
                   ylim = c(0, max(prop_en_million) * 1.15))

# Finder den højeste værdi
max_val_1mil <- max(prop_en_million)

# Sætter teksten
text(x = bp_1mil[which.max(prop_en_million)], 
     y = max_val_1mil + 0.5, 
     label = paste0(round(max_val_1mil, 1), " %"), 
     font = 2)

# -------------------------------------------------------------------------
# Opgave 3.4: Matrix med 5 rækker og 2 kolonner
# -------------------------------------------------------------------------
fast_kolonne <- 2:6
tilfældig_kolonne <- sample(c(1, 2, 3, 5, 6))

matrix_kombineret <- cbind(fast_kolonne, tilfældig_kolonne)
print(matrix_kombineret)
matrix_opg <- as.data.frame(matrix_kombineret)
View(matrix_opg)
