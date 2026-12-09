library(dplyr)
library(stringr)
library(dkstat)
library(ggplot2)
library(ggcorrplot)

Bolig_siden <- read.csv("Bolig_siden.csv", sep = ";", dec = ",") 

# -------------------------------------------------------------------------
# Opgave 2.1 & 2.2: Datarensning
# Vi renser data FØR vi laver korrelationer og summary, da summary og 
# korrelationer kræver, at tallene faktisk er læst som tal (numeric).
# -------------------------------------------------------------------------

# Omdøber kolonner med rename (nyt_navn = gammelt_navn)
Bolig_siden <- Bolig_siden %>%
  rename(
    månedlig_udgifter = mdudg,
    grundens_størrelse = grund,
    husets_størrelse = størrelse,
    bygge_år = opført
  )

# Rensning af variabler for tekst og punktummer
# gsub() erstatter mønstre. "\\." fanger punktummer.
Bolig_siden$pris <- as.numeric(gsub("kr.|\\.", "", Bolig_siden$pris))
Bolig_siden$kvmpris <- as.numeric(gsub("\\.", "", Bolig_siden$kvmpris))
Bolig_siden$månedlig_udgifter <- as.numeric(gsub("\\.", "", Bolig_siden$månedlig_udgifter))
Bolig_siden$grundens_størrelse <- as.numeric(gsub("\\.", "", Bolig_siden$grundens_størrelse))
Bolig_siden$liggetid <- as.numeric(gsub("dage|dag| ", "", Bolig_siden$liggetid))

# Konvertering af de variabler, der allerede er rene og laver dem numeric
Bolig_siden$husets_størrelse <- as.numeric(Bolig_siden$husets_størrelse)
Bolig_siden$værelser <- as.numeric(Bolig_siden$værelser)
Bolig_siden$bygge_år <- as.numeric(Bolig_siden$bygge_år)

# Konvertering af kategoriske variabler til factors
Bolig_siden$vejnr <- as.factor(Bolig_siden$vejnr)
Bolig_siden$postnr <- as.factor(Bolig_siden$postnr)
Bolig_siden$vej <- as.factor(Bolig_siden$vej)
Bolig_siden$by <- as.factor(Bolig_siden$by)

# Tjekker at alt er den korrekte variabel
str(Bolig_siden)
summary(Bolig_siden)

# ------------------------------------------------------------------------------
# Opgave 2.2: Beregn korrelation mellem husets størrelse og boligens pris
# Vi anvender cor() frem for lm(), og husker at håndtere manglende værdier
# ------------------------------------------------------------------------------
korrelation_pris_vs_størrelse <- cor(Bolig_siden$husets_størrelse, Bolig_siden$pris, use = "complete.obs")

print(paste("Korrelation mellem pris og husets_størrelse:", round(korrelation_pris_vs_størrelse, 2)))

# -------------------------------------------------------------------------
# Opgave 2.3: Lineær Regression
# Bruger 'data = Bolig_siden' frem for at oprette x og y variabler manuelt.
# -------------------------------------------------------------------------

# Henter og forbereder data fra Danmarks Statistik (DST)
my_query <- list(
  PNR20 = "*",
  Tid = "2026"
)

dst_data <- dst_get_data(table = "POSTNR1", query = my_query)

dst_data <- dst_data %>%
  rename(
    indbyggertal = value
  ) %>%
  mutate(
    # Trækker kun de 4 første tal ud af teksten (postnummeret):
    postnr = str_extract(PNR20, "^[0-9]{4}"),
    
    # Intervaller til bytyper inspireret af DST's Byopgørelse:
    bycat = case_when(
      indbyggertal < 1000  ~ "landsby",
      indbyggertal < 5000  ~ "lille by",
      indbyggertal < 15000 ~ "almindelig by",
      indbyggertal < 50000 ~ "større by",
      TRUE                 ~ "storby"
    )
  )

# Låser rækkefølgen så regressionen og plots har "landsby" som basis
dst_data$bycat <- factor(
  dst_data$bycat, 
  levels = c("landsby", "lille by", "almindelig by", "større by", "storby")
)

# Fletter DST by-kategorier sammen med Bolig_siden. Sørger for at begge postnr-kolonner er tekst (character), så de kan matches
Bolig_siden$postnr <- as.character(Bolig_siden$postnr)

# Fletter 'bycat' fra dst_data ind i Bolig_siden baseret på 'postnr'
Bolig_siden <- Bolig_siden %>%
  left_join(select(dst_data, postnr, bycat), by = "postnr")

#-------------------------------------------------------------------------------
# Lineære regression
#-------------------------------------------------------------------------------
# 1. Husets størrelse
mod_størrelse <- lm(kvmpris ~ husets_størrelse, data = Bolig_siden)
print(paste("R-squared for husets størrelse:", round(summary(mod_størrelse)$r.squared, 4)))

# 2. Værelser
mod_værelser <- lm(kvmpris ~ værelser, data = Bolig_siden)
print(paste("R-squared for værelser:", round(summary(mod_værelser)$r.squared, 4)))

# 3. Opført (årstal / alder)
mod_opført <- lm(kvmpris ~ bygge_år, data = Bolig_siden)
print(paste("R-squared for bygge år:", round(summary(mod_opført)$r.squared, 4)))

# 4. Grundens størrelse
mod_grund <- lm(kvmpris ~ grundens_størrelse, data = Bolig_siden)
print(paste("R-squared for grundens størrelse:", round(summary(mod_grund)$r.squared, 4)))

# 5. By-kategori (Vores feature engineered DST-variabel frem for rå 'by')
mod_bycat <- lm(kvmpris ~ bycat, data = Bolig_siden)
print(paste("R-squared for By-kategori (DST):", round(summary(mod_bycat)$r.squared, 4)))

# -------------------------------------------------------------------------
# Korrelationsmatrix for numeriske variabler
# -------------------------------------------------------------------------
# Udvælger udelukkende de NUMERISKE variabler til korrelationsmatricen
udvalgte_variabler <- subset(Bolig_siden, select = c(kvmpris, husets_størrelse, værelser, bygge_år, månedlig_udgifter, grundens_størrelse))

# Beregner korrelationsmatrix og runder til 2 decimaler
korrelations_matrix <- round(cor(udvalgte_variabler, use = "complete.obs"), 2)

print("Korrelationsmatrix:")
print(korrelations_matrix)

# ------------------------------------------------------------------------------
# Visualisering
# ------------------------------------------------------------------------------
# Samler R-squared resultaterne i en overskuelig data.frame direkte fra dine modeller
r2_resultater <- data.frame(
  Variabel = c("Husets størrelse", "Værelser", "Byggeår", "Grundens størrelse", "By-kategori (DST)"),
  R_squared = c(
    summary(mod_størrelse)$r.squared,
    summary(mod_værelser)$r.squared,
    summary(mod_opført)$r.squared,
    summary(mod_grund)$r.squared,
    summary(mod_bycat)$r.squared
  )
)

# 2. Plotter resultaterne med ggplot2
ggplot(r2_resultater, aes(x = reorder(Variabel, R_squared), y = R_squared, 
                          # Fremhæver By-kategori med en anden farve for at understøtte pointen
                          fill = Variabel == "By-kategori (DST)")) +
  geom_col(color = "black", alpha = 0.8) +
  
  # Tilføjer tallene på toppen af søjlerne (omregnet til procent for let læselighed)
  geom_text(aes(label = paste0(round(R_squared * 100, 1), " %")), 
            hjust = -0.2, size = 4) +
  
  # Vender plottet, så teksten er nem at læse
  coord_flip() +
  
  # Definerer farverne (f.eks. grå for de lave, rød for den vigtigste)
  scale_fill_manual(values = c("TRUE" = "#C0392B", "FALSE" = "#BDC3C7")) +
  
  # Fjerner den overflødige signaturforklaring
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold", size = 14)) +
  
  # Tekst og titler
  labs(
    title = "Boligernes lokation har den højeste forklaringsgrad for Kvadratmeterpris",
    subtitle = "Lokation (DST) forklarer markant mere end boligens fysiske rammer",
    x = "",
    y = "Forklaringsgrad",
    caption = "Kilde: Egen beregning baseret på scrapet data og dkstat"
  ) +
  # Giver lidt ekstra plads på y-aksen, så teksten ikke bliver skåret af
  scale_y_continuous(limits = c(0, max(r2_resultater$R_squared) * 1.2))

# Vi bygger videre på din eksisterende matrix:
# korrelations_matrix <- round(cor(udvalgte_variabler, use = "complete.obs"), 2)

# Omdanner matricen til et visuelt heatmap
ggcorrplot(korrelations_matrix,
           # type = "lower" fjerner den øverste halvdel, da den bare er et spejlbillede
           type = "lower", 
           
           # lab = TRUE sætter selve korrelationstallene ind i firkanterne
           lab = TRUE, 
           lab_size = 4,
           
           # Farveskala (fra stærk negativ (rød), neutral (hvid), til stærk positiv (blå))
           colors = c("#E46726", "white", "#6D9EC1"),
           
           title = "Korrelationsmatrix for numeriske variabler",
           ggtheme = theme_minimal()) +
  
  # Gør teksten på akserne lidt mere læselig
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))

# ==============================================================================
# Scatterplot pr. bykategori + endogenitet
# ==============================================================================
# Scatterplot af pris mod husets størrelse farvekodet efter bykategori
graf_pris_str <- ggplot(subset(Bolig_siden, !is.na(bycat)),
                        aes(x = husets_størrelse, y = pris / 1e6, color = bycat)) +
  geom_point(alpha = 0.45, size = 1.8) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  # Zoomer ind uden at slette dyre huse fra selve regressionslinjerne
  coord_cartesian(xlim = c(0, 350), ylim = c(0, 12)) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    plot.subtitle = element_text(size = 9.5, color = "#4d4d4d"),
    plot.caption = element_text(hjust = 1, face = "italic", color = "darkgray"),
    legend.position = "bottom",
    legend.title = element_blank()
  ) +
  labs(
    title = "Prisen stiger langt stejlere med størrelsen i storbyer end i landsbyer",
    subtitle = "Sammenhæng mellem boligstørrelse og pris opdelt på bykategori (zoomet til 0–12 mio. kr.)",
    x = "Boligens størrelse (m²)",
    y = "Boligpris (mio. kr.)",
    caption = "Kilde: Boligsiden.dk og Danmarks Statistik (POSTNR1)"
  )

print(graf_pris_str)

# ==============================================================================
# Scatterplot pr. bykategori + endogenitet - opdelt i 5 små grafer
# ==============================================================================
graf_pris_str <- ggplot(subset(Bolig_siden, !is.na(bycat)),
                        aes(x = husets_størrelse, y = pris / 1e6)) +
  geom_point(alpha = 0.25, size = 1.2, color = "grey50") +
  geom_smooth(aes(color = bycat), method = "lm", se = FALSE, linewidth = 1.1) +
  facet_wrap(~ bycat, nrow = 1) +
  coord_cartesian(xlim = c(0, 350), ylim = c(0, 11)) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    plot.subtitle = element_text(size = 9.5, color = "#4d4d4d"),
    plot.caption = element_text(hjust = 1, face = "italic", color = "darkgray"),
    legend.position = "none",
    strip.text = element_text(face = "bold", size = 10)
  ) +
  labs(
    title = "Prisen stiger langt stejlere med størrelsen i storbyer end i landsbyer",
    subtitle = "Sammenhæng mellem boligstørrelse og pris opdelt på bykategori (zoomet til 0–10 mio. kr.)",
    x = "Boligens størrelse (m²)",
    y = "Boligpris (mio. kr.)",
    caption = "Kilde: Boligsiden.dk og Danmarks Statistik (POSTNR1)"
  )

print(graf_pris_str)
