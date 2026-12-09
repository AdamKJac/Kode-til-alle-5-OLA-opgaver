library(tidyr)
library(dplyr)
library(ggplot2)

# -------------------------------------------------------------------------
# Opgave 4.1: Månedlige observationer
# -------------------------------------------------------------------------

klasse_vektor <- rep(c("A", "B", "C", "D"), each = 9)
uge_vektor <- rep(seq(1, 9), times = 4)
score_vektor <- sample(1:10, size = 36, replace = TRUE)

opgave_fire_df <- data.frame(
  Klasse = klasse_vektor,
  Uge = uge_vektor,
  Score = score_vektor
)

View(head(opgave_fire_df))

# -------------------------------------------------------------------------
# Opgave 4.2: Kvartalsvise observationer (Loop og gennemsnit)
# -------------------------------------------------------------------------
# Forbereder en tom dataframe med de korrekte kolonner og datatyper
opgave_fire_to_df <- data.frame(
  Klasse = character(),
  Uge = numeric(),
  Score = numeric()
)

# Kører et loop igennem alle rækker i den oprindelige dataframe
for (i in 1:nrow(opgave_fire_df)) {
  
# Modulo-operatoren (%%) tjekker om 'i' kan divideres rent med 3. Dette sikrer, at koden kun udløses ved hver tredje række
  if (i %% 3 == 0) {
    
    # Beregner gennemsnittet af den aktuelle række (i) og de to forrige (i-1, i-2). Tilsidst afrunder vi til to decimaler
    gns_score <- round(mean(opgave_fire_df$Score[(i-2):i]), 2)
    
    # Udtrækker Klasse og Uge for den pågældende række
    aktuel_klasse <- opgave_fire_df$Klasse[i]
    aktuel_uge <- opgave_fire_df$Uge[i]
    
    # Opretter en midlertidig 1x3 dataframe
    temp_df <- data.frame(
      Klasse = aktuel_klasse, 
      Uge = aktuel_uge, 
      Score = gns_score
    )
    
    # Binder den nye række sammen med vores modtager-dataframe
    opgave_fire_to_df <- rbind(opgave_fire_to_df, temp_df)
  }
}

print(opgave_fire_to_df)
View(opgave_fire_to_df)

# -------------------------------------------------------------------------
# Opgave 4.3: Pivotering (Long til Wide format)
# -------------------------------------------------------------------------

# Pivotering fra long til wide format med pivot_wider
opgave_fire_pivot <- pivot_wider(opgave_fire_to_df, 
                                       names_from = Klasse, 
                                       values_from = Score)

print(opgave_fire_pivot)
View(opgave_fire_pivot)
