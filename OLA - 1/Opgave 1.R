# Indlæs nødvendige pakker
library(readxl)
library(dplyr)
library(ggplot2)
library(scales)

# Indlæser datasættet
Bolig_siden <- read.csv("Bolig_siden.csv", sep = ";", dec = ",") 

# -------------------------------------------------------------------------
# Opgave 1.1: Find to specifikke boliger
# -------------------------------------------------------------------------

# Find huset på Tousvej
tousvej_hus <- Bolig_siden[Bolig_siden$vej == "tousvej" & Bolig_siden$vejnr == 106, ]

# Den metode der automatisk fjerner NA-rækkerne
tousvej_hus <- subset(Bolig_siden, vej == "tousvej" & vejnr == 106)

View(tousvej_hus)

# Find huset på Egevej
egevej_hus <- Bolig_siden[Bolig_siden$vej == "egevej" & Bolig_siden$vejnr == 20 & Bolig_siden$pris == "4.795.000 kr.", ]

# Den metode der automatisk fjerner NA-rækkerne
egevej_hus <- subset(Bolig_siden, vej == "egevej" & vejnr == 20)

View(egevej_hus)

# -------------------------------------------------------------------------
# Opgave 1.2: Vælg 2 tilfældige boliger
# -------------------------------------------------------------------------

# Sætter et "seed" så trækningen giver de samme boliger hver gang koden køres.
set.seed(123) 

tilfaeldige_raekker <- sample(1:nrow(Bolig_siden), 2)
to_tilfaeldige_huse <- Bolig_siden[tilfaeldige_raekker, ]
View(to_tilfaeldige_huse)

# -------------------------------------------------------------------------
# Opgave 1.3: Beskriv variabler og håndtér NA-værdier
# -------------------------------------------------------------------------

# Få et samlet overblik over antallet af NA-værdier pr. kolonne
samlet_na <- sum(is.na(Bolig_siden))
print(samlet_na)
na_oversigt <- colSums(is.na(Bolig_siden))
print(na_oversigt)

# Undersøger om NA-værdierne følger et mønster.
rækker_med_na <- Bolig_siden[!complete.cases(Bolig_siden), ]

# Åbner rækkerne med fejl/NA i et vindue for manuelt at aflæse mønsteret.
View(rækker_med_na)

# Fjerner eventuelt rækker hvor 'liggetid' er NA
#Bolig_siden_clean <- Bolig_siden[!is.na(Bolig_siden$liggetid), ]

# ------------------------------------------------------------------------------
# Plots til visualisering
# ------------------------------------------------------------------------------
# Beregner procentdelen af manglende data pr. kolonne
na_procent <- colMeans(is.na(Bolig_siden)) * 100
na_df <- data.frame(
  Variabel = names(na_procent),
  Procent_Manglende = as.numeric(na_procent)
)
# Beholder kun de variabler, der faktisk mangler data
na_df <- subset(na_df, Procent_Manglende > 0)

# Samler variablerne: 
# Definerer de primære variabler med store mangler. Resten omdøbes til "Andet".
hoved_variabler <- c("vej", "vejnr", "postnr", "by", "liggetid")
na_df$Variabel <- ifelse(na_df$Variabel %in% hoved_variabler, na_df$Variabel, "Andet")

# Aggregerer datasættet, så de mange "Andet"-rækker smelter sammen til én
na_df <- aggregate(Procent_Manglende ~ Variabel, data = na_df, FUN = mean)

# Plotter
ggplot(na_df, aes(x = reorder(Variabel, -Procent_Manglende), y = Procent_Manglende)) +
  geom_bar(stat = "identity", fill = "#2C3E50", width = 0.6) +
  
  # Datalabels: Indsætter procenter over søjlerne. 
  # sprintf("%.1f %%", ...) sikrer én decimal, og vjust = -0.5 løfter teksten over søjlen.
  geom_text(aes(label = sprintf("%.1f %%", Procent_Manglende)), 
            vjust = -0.5, size = 4.5, fontface = "bold", color = "#2C3E50") +
  
  theme_minimal() +
  labs(
    title = "Næsten 7% svarende til 173 af boligerne mangler data for hele deres adresseblok",
    subtitle = "Ud af de 738 NA-værdier befinder hele 692 af dem sig i adresseblokken (vej, vejnr, postnr og by).",
    x = "Datasættets variabler",
    y = "Manglende observationer (%)",
    caption = "Kilde: Boligsiden.dk (Scrapet CSV-fil)"
  ) +
  
  # Y-akse justering: expand = expansion(...) skaber 15% ekstra luft i toppen 
  # af grafen, så vores nye tekstlabels ikke bliver skåret over af billedkanten.
  scale_y_continuous(labels = label_number(suffix = " %"), expand = expansion(mult = c(0, 0.15))) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    plot.title = element_text(face = "bold", size = 14)
  )
