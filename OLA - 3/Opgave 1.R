# ==============================================================================
# 0. INDLÆS PAKKER
# ==============================================================================
library(dkstat)
library(tidyr)
library(dplyr)
library(ggplot2)
library(lubridate)
library(scales)

# ==============================================================================
# HENTER OG KLARGØR FORBRUGERFORVENTNINGER (FORV1)
# ==============================================================================
forv1_meta <- dst_meta(table = "FORV1")
spoergsmaal_liste <- forv1_meta$values$INDIKATOR$text

# Vælger alle spørgsmål undtagen (Forbrugertillidsindikatoren og 'Anser det som fornuftigt')
spoergsmaal_liste <- spoergsmaal_liste[!grepl("Forbrugertillidsindikatoren|Anser det som fornuftigt", spoergsmaal_liste)]

forv1_maaned <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = spoergsmaal_liste, Tid = "*"),
  meta_data = forv1_meta,
  lang = "da",
  parse_dst_tid = FALSE
)

# Beholder januar 2000 og frem
forv1_maaned <- forv1_maaned[forv1_maaned$TID >= "2000M01", ]

# Laver spørgsmålene til kolonner
forv1_maaned <- pivot_wider(forv1_maaned, id_cols = TID, names_from = INDIKATOR, values_from = value)
forv1_maaned <- as.data.frame(forv1_maaned)
forv1_maaned <- forv1_maaned[order(forv1_maaned$TID), ]
rownames(forv1_maaned) <- NULL

# Laver måneder til kvartaler
maaned_num <- as.numeric(substr(forv1_maaned$TID, 6, 7))
kvartal_tekst <- paste0(substr(forv1_maaned$TID, 1, 4), "K", ceiling(maaned_num / 3))

# Beregner gennemsnit pr. kvartal
forv1_kvartal <- aggregate(forv1_maaned[, -1], by = list(TID = kvartal_tekst), FUN = mean)

# ==============================================================================
# VENDER FORTEGN PÅ F6, F7 OG F8
# ==============================================================================
# Vender fortegnet så et fald i priser/arbejdsløshed trækker indikatoren op i stedet for ned.
forv1_kvartal <- forv1_kvartal %>%
  mutate(
    `F6 Priser i dag, sammenlignet med for et år siden` = `F6 Priser i dag, sammenlignet med for et år siden` * -1,
    `F7 Priser om et år, sammenlignet med i dag` = `F7 Priser om et år, sammenlignet med i dag` * -1,
    `F8 Arbejdsløsheden om et år, sammenlignet med i dag` = `F8 Arbejdsløsheden om et år, sammenlignet med i dag` * -1
  )

# ==============================================================================
# KØR LOOP FOR ALLE 2.047 KOMBINATIONER PÅ RENE DATA
# ==============================================================================
# Vi bruger det oprindelige '- 1', da DI- og DST-indikatorerne ikke er lagt ind endnu
antal_spm <- ncol(forv1_kvartal) - 1 
kombinationer_liste <- list()

for (k in 1:antal_spm) {
  antal_komb_k <- choose(antal_spm, k)
  komb_matrix <- matrix(0, ncol = antal_komb_k, nrow = nrow(forv1_kvartal))
  
  for (i in 1:nrow(forv1_kvartal)) {
    # Regner på de 11 spørgsmål (kolonne 2 og frem)
    komb_matrix[i, ] <- colMeans(matrix(as.numeric(combn(forv1_kvartal[i, 2:ncol(forv1_kvartal)], k)), nrow = k))
  }
  kombinationer_liste[[k]] <- komb_matrix
}

alle_kombinationer_matrix <- do.call(cbind, kombinationer_liste)

# Gør matrixen til en dataframe og tilføjer TID_kvartal
indikator_kombinationer <- as.data.frame(alle_kombinationer_matrix)
indikator_kombinationer$TID_kvartal <- forv1_kvartal$TID 

# ==============================================================================
# BEREGN DI'S OG DST'S INDIKATORER
# ==============================================================================
# Finder automatisk kolonnerne ud fra deres F-kode og tager gennemsnittet pr. række
di_kolonner  <- grepl("^F2 |^F4 |^F9 |^F10 ", colnames(forv1_kvartal))
dst_kolonner <- grepl("^F2 |^F3 |^F4 |^F5 |^F9 ", colnames(forv1_kvartal))

# Tilføjes direkte til indikator_kombinationer, så det oprindelige datasæt ikke forstyrres
indikator_kombinationer <- indikator_kombinationer %>%
  mutate(
    DI_indikator  = rowMeans(forv1_kvartal[, di_kolonner]),
    DST_indikator = rowMeans(forv1_kvartal[, dst_kolonner])
  )

# ==============================================================================
# HENT OG BEREGN PRIVATFORBRUG (REALVÆKST)
# ==============================================================================
nkn1_meta <- dst_meta("NKN1")

query_privatforbrug <- list(
  TRANSAKT = "P.31 Husholdningernes forbrugsudgifter", 
  PRISENHED = "2020-priser, kædede værdier, (mia. kr.)",
  SÆSON = "Sæsonkorrigeret",
  Tid = "*" 
)

privatforbrug_raadata <- dst_get_data(table = "NKN1", query = query_privatforbrug)

privatforbrug_vaekst <- privatforbrug_raadata %>%
  filter(TID >= as.Date("1999-01-01")) %>%
  arrange(TID) %>%
  mutate(Vaekst_YOY_procent = ((value - lag(value, n = 4)) / lag(value, n = 4)) * 100) %>%
  filter(TID >= as.Date("2000-01-01")) %>%
  mutate(
    Aar = year(TID),
    Kvartal = quarter(TID),
    TID_kvartal = paste0(Aar, "K", Kvartal)
  ) %>%
  select(TID_kvartal, Realforbrug = value, Vaekst_YOY_procent)

# ==============================================================================
# FLET DATA OG FIND DEN BEDSTE INDIKATOR
# ==============================================================================
samlet_analyse_data <- inner_join(indikator_kombinationer, privatforbrug_vaekst, by = "TID_kvartal")

# Test alle indikator-kolonner (V1 til V2047) mod realvæksten
antal_kombinationer <- ncol(alle_kombinationer_matrix)
r2_vaerdier <- numeric(antal_kombinationer)

for (j in 1:antal_kombinationer) {
  model_komb <- lm(samlet_analyse_data$Vaekst_YOY_procent ~ samlet_analyse_data[[j]])
  r2_vaerdier[j] <- summary(model_komb)$r.squared
}

# Udtræk R^2 for den bedste maskin-indikator, DI's indikator og DST's indikator
bedste_r2 <- max(r2_vaerdier)
bedste_indikator_index <- which.max(r2_vaerdier)

model_DI <- lm(Vaekst_YOY_procent ~ DI_indikator, data = samlet_analyse_data)
di_r2 <- summary(model_DI)$r.squared

model_DST <- lm(Vaekst_YOY_procent ~ DST_indikator, data = samlet_analyse_data)
dst_r2 <- summary(model_DST)$r.squared

# ==============================================================================
# UDSKRIVER RESULTATERNE TIL OPGAVE 1.2
# ==============================================================================
cat("--- RESULTATER TIL OPGAVE 1.2 ---\n")
cat("Højeste R^2 er:", round(bedste_r2, 4), "(findes i kolonne V", bedste_indikator_index, ")\n", sep = "")

# Træker navnene på de 11 spørgsmål ud fra dit datasæt
spoergsmaal_navne <- colnames(forv1_kvartal)[2:ncol(forv1_kvartal)]

# Genskaber listen over alle kombinationer (med tekst i stedet for tal)
kombinationer_navne <- c()
for (k in 1:length(spoergsmaal_navne)) {
  aktuelle_komb <- combn(spoergsmaal_navne, k, simplify = FALSE)
  kombinationer_navne <- c(kombinationer_navne, sapply(aktuelle_komb, paste, collapse = " + "))
}

# Slå direkte op på den vindende plads for at se spørgsmålene
kombinationer_navne[952]
cat("Dansk Industris R^2 er:", round(di_r2, 4), "\n")
cat("Danmarks Statistiks R^2 er:", round(dst_r2, 4), "\n\n")

r2_sammenligning <- data.frame(
  Indikator = c("Optimal Indikator (Algoritme)", "DI's Indikator", "DST's Indikator"),
  R_squared = c(round(bedste_r2, 4), round(di_r2, 4), round(dst_r2, 4))
)

print(r2_sammenligning, row.names = FALSE)

# ==============================================================================
# TOP 10 OVER BEDSTE INDIKATORER & KORRELATION
# ==============================================================================
# Saml alle resultater i én samlet dataframe
alle_indikator_resultater <- data.frame(
  ID = paste0("V", 1:length(r2_vaerdier)), # Viser præcis hvilken V-kolonne det er
  Antal_spm = sapply(strsplit(kombinationer_navne, "\\+"), length), 
  Spørgsmål = kombinationer_navne,
  R_squared = round(r2_vaerdier, 4),
  Korrelation = round(sqrt(r2_vaerdier), 4)
)

# Sortér efter højeste R^2 og gem de 10 bedste
top_10_indikatorer <- alle_indikator_resultater %>%
  arrange(desc(R_squared)) %>%
  head(10)

# Udskriv resultatet pænt
cat("\n--- TOP 10 BEDSTE INDIKATORER (ALGORITME) ---\n")
print(top_10_indikatorer, row.names = FALSE)

# ==============================================================================
# OPGAVE 1.4 - KIGGER PÅ FAKTISKE VINDER OG VORES ANALYTISKE BUD
# ==============================================================================
# Klargør begge indikatorer i datasættet
samlet_analyse_data$Algoritme_Vinder <- samlet_analyse_data[[bedste_indikator_index]] # Maskinens vinder (højeste R^2)
samlet_analyse_data$Kvalitativ_Vinder <- samlet_analyse_data[["V952"]]                # Jeres udvalgte vinder (>1 spm)

# Byger to separate regressionsmodeller
model_algo <- lm(Vaekst_YOY_procent ~ Algoritme_Vinder, data = samlet_analyse_data)
model_kval <- lm(Vaekst_YOY_procent ~ Kvalitativ_Vinder, data = samlet_analyse_data)

# Sortér data og træk de 2 absolut nyeste kvartaler ud
indikator_kombinationer <- indikator_kombinationer[order(indikator_kombinationer$TID_kvartal), ]
seneste_to_kvartaler <- tail(indikator_kombinationer, 2)

kvartaler_navne <- seneste_to_kvartaler$TID_kvartal
algo_tal <- seneste_to_kvartaler[[bedste_indikator_index]]
kval_tal <- seneste_to_kvartaler[["V952"]]

# Gør dataen klar og kør forudsigelserne
nye_data_algo <- data.frame(Algoritme_Vinder = algo_tal)
nye_data_kval <- data.frame(Kvalitativ_Vinder = kval_tal)

forudsigelser_algo <- predict(model_algo, newdata = nye_data_algo)
forudsigelser_kval <- predict(model_kval, newdata = nye_data_kval)

# Udskriver resultaterne flot og adskilt
cat("\n--- FORUDSIGELSE 1: Den matematiske bedste indikator (Kolonne V", bedste_indikator_index, ") ---\n", sep = "")
for (i in 1:length(kvartaler_navne)) {
  cat(kvartaler_navne[i], "- Forventet realvækst:", round(forudsigelser_algo[i], 2), 
      "% (Forbrugertillid:", round(algo_tal[i], 2), ")\n")
}

cat("\n--- FORUDSIGELSE 2: VORES KVALITATIVE bedste indikator (Kolonne V952) ---\n")
for (i in 1:length(kvartaler_navne)) {
  cat(kvartaler_navne[i], "- Forventet realvækst:", round(forudsigelser_kval[i], 2), 
      "% (Forbrugertillid:", round(kval_tal[i], 2), ")\n")
}

# ==============================================================================
# OPGAVE 1.5: TOP 10 BEDSTE MIKRO-INDIKATORER
# ==============================================================================
# Vi filtrerer 'alle_indikator_resultater', så vi udelukker alle indikatorer der indeholder makro-spørgsmål (Danmarks økonomi, priser, arbejdsløshed).
mikro_indikator_resultater <- alle_indikator_resultater %>%
  filter(!grepl("Danmarks|Priser|Arbejdsløsheden", Spørgsmål))

# Sortér efter højeste R^2 og gem de 10 bedste mikro-indikatorer
top_10_mikro_indikatorer <- mikro_indikator_resultater %>%
  arrange(desc(R_squared)) %>%
  head(10)

# Udskriv resultatet som en pæn tabel i konsollen
cat("\n--- TOP 10 BEDSTE RENE MIKRO-INDIKATORER ---\n")
print(top_10_mikro_indikatorer, row.names = FALSE)

# ==============================================================================
# VISUALISERINGER TIL FREMLÆGGELSER
# ==============================================================================
# Klargør dataen og dato-format til x-aksen
graf_data <- samlet_analyse_data %>%
  mutate(
    # Trækker år og kvartal ud fra "2000K1" formatet
    Aar_num = as.numeric(substr(TID_kvartal, 1, 4)),
    Kvartal_num = as.numeric(substr(TID_kvartal, 6, 6)),
    # Skaber en rigtig dato (første dag i kvartalet) for at få en pæn x-akse
    Dato = make_date(Aar_num, (Kvartal_num - 1) * 3 + 1, 1)
  )

# Opsætning af skaleringsfaktor
# Væksten svinger typisk mellem -8 og +8, mens indikatorer går fra -30 til +30. Vi ganger væksten med 3, så søjlerne visuelt passer sammen med linjerne.
skaleringsfaktor <- 3 

# Bygger den dynamiske graf
graf_opgave1 <- ggplot(data = graf_data, aes(x = Dato)) +
  
  # Blå søjler for forbrugsvækst (ganges med skaleringsfaktoren for at passe ind)
  geom_col(aes(y = Vaekst_YOY_procent * skaleringsfaktor, fill = "Årlig realvækst i privatforbruget (højre akse)"),
           alpha = 0.75, width = 70) +
  
  # Mørkegrå linje for DI's forbrugertillidsindikator
  geom_line(aes(y = DI_indikator, color = "DI's indikator"), linewidth = 0.9) +
  
  # Mørkegrøn linje for DST's officielle forbrugertillidsindikator
  geom_line(aes(y = DST_indikator, color = "DST's forbrugertillidsindikator"), linewidth = 0.9) +
  
  # Rød linje for jeres kvalitative vinderindikator (V952)
  geom_line(aes(y = V952, color = "Vores vinderindikator (V952)"), linewidth = 1.1) +
  
  # Dobbelt y-akse:
  scale_y_continuous(
    name = "Nettotal", # Primær akse (venstre) til linjerne
    # Sekundær akse (højre) til søjlerne (divideret tilbage til reelle %)
    sec.axis = sec_axis(~ . / skaleringsfaktor, name = "Pct.")
  ) +
  
  # Opsætning af farver
  scale_fill_manual(values = c("Årlig realvækst i privatforbruget (højre akse)" = "#1fa3d9")) +
  scale_color_manual(values = c(
    "DI's indikator" = "#5c5c5c",
    "DST's forbrugertillidsindikator" = "#2e8b57",
    "Vores vinderindikator (V952)" = "#d93b1f"
  )) +
  
  # Pæn formatering af x-aksen, så den viser to-cifrede årstal (f.eks. "00", "01")
  scale_x_date(date_labels = "%y", date_breaks = "1 year", expand = c(0, 0)) +
  
  # Titel, undertitel og kilde
  labs(
    title = "Vores indikator (V952) rammer privatforbruget langt bedre end DI og DST – især efter 2023",
    subtitle = "Sammenligning af vores vinderindikator (V952) med DI's og DST's indikatorer fra 2000 og frem",
    x = "År",
    caption = "Kilde: Danmarks Statistik (FORV1 & NKN1) og egne beregninger"
  ) +
  
  # Pænt tema og layout
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "#4d4d4d"),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.box = "vertical",
    axis.title.y.right = element_text(angle = 0, vjust = 1, hjust = 1),
    axis.title.y.left = element_text(angle = 0, vjust = 1, hjust = 0),
    panel.grid.minor = element_blank() # Fjerner de små baggrundsstreger
  )

# Viser grafen
print(graf_opgave1)
