library(dkstat)
library(ggplot2)
library(dplyr)
library(lubridate)

# Henter Forbrugertilliden (FORV1)
query_forv <- list(INDIKATOR = "Forbrugertillidsindikatoren", Tid = "*")
forv_data <- dst_get_data(table = "FORV1", query = query_forv, lang = "da")

# Henter Privatforbruget (NKN1)
query_nkn1 <- list(
  TRANSAKT = "P.31 Husholdningernes forbrugsudgifter", 
  PRISENHED = "2020-priser, kædede værdier, (mia. kr.)",
  SÆSON = "Sæsonkorrigeret",
  Tid = "*" 
)
nkn1_data <- dst_get_data(table = "NKN1", query = query_nkn1, lang = "da")

# ==============================================================================
# DATAKLARGØRING
# ==============================================================================
# Klargør Forbrugertillid (Gennemsnit pr. kvartal)
forv_data$Aar <- as.numeric(format(forv_data$TID, "%Y"))
forv_data$Maaned <- as.numeric(format(forv_data$TID, "%m"))
forv_data$Kvartal <- ceiling(forv_data$Maaned / 3)

forv_kvt <- aggregate(value ~ Aar + Kvartal, data = forv_data, FUN = mean)
colnames(forv_kvt)[3] <- "Tillid"

# Klargør Privatforbrug (NKN1)
nkn1_data$Aar <- as.numeric(format(nkn1_data$TID, "%Y"))
nkn1_data$Maaned <- as.numeric(format(nkn1_data$TID, "%m"))
nkn1_data$Kvartal <- ceiling(nkn1_data$Maaned / 3)

nkn1_kvt <- nkn1_data[, c("Aar", "Kvartal", "value")]
colnames(nkn1_kvt)[3] <- "Forbrug"

# Fleter og sorter dataen
df_alle <- merge(nkn1_kvt, forv_kvt, by = c("Aar", "Kvartal"))
df_alle <- df_alle[order(df_alle$Aar, df_alle$Kvartal), ]

# Beregner vækst og forskyd data manuelt
n <- nrow(df_alle)

# Beregner YoY vækst: Nuværende kvartal divideret med samme kvartal året før
df_alle$Vaekst_YOY <- c(rep(NA, 4), (df_alle$Forbrug[5:n] / df_alle$Forbrug[1:(n-4)]) - 1)

# Skaber binær Y-variabel (1 = Positiv vækst, 0 = Fald/Stilstand)
df_alle$Positiv_Vaekst <- ifelse(df_alle$Vaekst_YOY > 0, 1, 0)

# FORSKYDER X-variablen: Træk tilliden 1 række (kvartal) ned for at forudsige fremtiden
df_alle$Tillid_Forrige_Kvartal <- c(NA, df_alle$Tillid[1:(n-1)])

# Fjerner NA-rækker (Sletter de første 4-5 kvartaler i 1990'erne, hvor væksten ikke kan beregnes)
df_alle <- na.omit(df_alle)

# ==============================================================================
# 3. BYG MACHINE LEARNING MODEL
# ==============================================================================
# Træner modellen på al historisk data til og med 2025
train_data <- df_alle[df_alle$Aar <= 2025, ]

model_alle <- glm(Positiv_Vaekst ~ Tillid_Forrige_Kvartal, 
                  data = train_data, 
                  family = "binomial")

cat("--- MODEL SUMMARY ---\n")
print(summary(model_alle))

# ==============================================================================
# 4. FORUDSIG NÆSTE KVARTAL - JULEHANDLEN 2026 4. KVARTAL
# ==============================================================================
# Sorterer og finder det absolut nyeste tillidstal fra DST
forv_kvt <- forv_kvt[order(forv_kvt$Aar, forv_kvt$Kvartal), ]
nyeste_data <- subset(forv_kvt, Aar == 2026 & Kvartal == 3)

tillid_nyeste <- nyeste_data$Tillid
aar_nyeste <- nyeste_data$Aar
kvartal_nyeste <- nyeste_data$Kvartal

nye_data_fremtid <- data.frame(Tillid_Forrige_Kvartal = tillid_nyeste)
prob_fremtid <- predict(model_alle, newdata = nye_data_fremtid, type = "response")

# Udregner hvilket kvartal dette tal reelt forudsiger
forudsig_kvartal <- ifelse(kvartal_nyeste == 4, 1, kvartal_nyeste + 1)
forudsig_aar <- ifelse(kvartal_nyeste == 4, aar_nyeste + 1, aar_nyeste)

cat("\n--- DYNAMISK FORUDSIGELSE ---\n")
cat("Nyeste forbrugertillid er fra", aar_nyeste, "K", kvartal_nyeste, "med værdien:", round(tillid_nyeste, 2), "\n")
cat("Sandsynlighed for at privatforbruget vokser (YoY) i", forudsig_aar, "K", forudsig_kvartal, "er:", 
    round(prob_fremtid * 100, 1), "%\n")

# ==============================================================================
# 5. VALIDER MODELLEN (CONFUSION MATRIX)
# ==============================================================================
# Lader modellen gætte på samtlige kvartaler i træningssettet (1992 - 2025)
train_data$Forudsagt_Sandsynlighed <- predict(model_alle, type = "response")
train_data$Forudsagt_Klasse <- ifelse(train_data$Forudsagt_Sandsynlighed > 0.5, 1, 0)

cat("\n--- CONFUSION MATRIX (ALLE KVARTALER 1992 - 2025) ---\n")
matrix_validering <- table(Faktisk = train_data$Positiv_Vaekst, 
                           Forudsagt = train_data$Forudsagt_Klasse)
print(matrix_validering)

# Udregner Accuracy = Træfsikkerhed
accuracy <- sum(diag(matrix_validering)) / sum(matrix_validering)
cat("\nTræfsikkerhed (Accuracy) på tværs af alle kvartaler:", round(accuracy * 100, 1), "%\n")
cat("Antal kvartaler testet:", nrow(train_data), "\n")

# Udtrækker de fire felter fra Confusion Matrix (rækker = Faktisk, kolonner = Forudsagt)
TN <- matrix_validering["0", "0"]  # Rigtigt forudsagt fald (10)
FP <- matrix_validering["0", "1"]  # Falsk optimisme (21)
FN <- matrix_validering["1", "0"]  # Falsk alarm om fald (5)
TP <- matrix_validering["1", "1"]  # Rigtigt forudsagt vækst (100)

naiv_baseline <- (TP + FN) / sum(matrix_validering)  # Altid gætte på vækst
sensitivity   <- TP / (TP + FN)                      # Andel fangede vækstkvartaler
specificity   <- TN / (TN + FP)                      # Andel fangede faldkvartaler
praecision_0  <- TN / (TN + FN)                      # Træfsikkerhed ved advarsel om fald

validering_noegletal <- data.frame(
  Metrik = c("Accuracy (samlet)", "Naiv baseline (altid vækst)", "Sensitivity (fanger vækst)",
             "Specificity (fanger fald)", "Præcision ved advarsel om fald"),
  Resultat_pct = round(c(accuracy, naiv_baseline, sensitivity, specificity, praecision_0) * 100, 1)
)
print(validering_noegletal, row.names = FALSE)

# ==============================================================================
# Visualisering af S-kurven - fra fremlæggelse feedback
# ==============================================================================
# Klargør punktet for 4. kvartal 2026 og venstre kant til hjælpelinjerne
punkt_2026 <- data.frame(
  Tillid = nye_data_fremtid$Tillid_Forrige_Kvartal,
  Prob   = as.numeric(prob_fremtid)
)
min_tillid <- min(train_data$Tillid_Forrige_Kvartal, na.rm = TRUE)

# S-kurven for logistisk regression
graf_skurve <- ggplot(train_data, aes(x = Tillid_Forrige_Kvartal, y = Positiv_Vaekst)) +
  
  # Faktiske historiske udfald (0 = fald, 1 = vækst)
  geom_point(alpha = 0.45, size = 2.5, color = "#5c5c5c") +
  
  # Logistisk S-kurve
  geom_smooth(
    method = "glm",
    method.args = list(family = "binomial"),
    se = FALSE,
    color = "#1fa3d9",
    linewidth = 1.2
  ) +
  
  # 50 %-beslutningsgrænse
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "grey40", linewidth = 0.6) +
  annotate(
    "text", x = min_tillid, y = 0.535,
    label = "Beslutningsgrænse (50 %)", hjust = 0, size = 3.3,
    color = "grey35", fontface = "italic"
  ) +
  
  # Stiplede hjælpelinjer og rødt punkt for julehandlen 2026 (4. kvartal)
  geom_segment(
    data = punkt_2026,
    aes(x = Tillid, xend = Tillid, y = 0, yend = Prob),
    linetype = "dotted", color = "#d93b1f", linewidth = 0.8
  ) +
  geom_segment(
    data = punkt_2026,
    aes(x = min_tillid, xend = Tillid, y = Prob, yend = Prob),
    linetype = "dotted", color = "#d93b1f", linewidth = 0.8
  ) +
  geom_point(
    data = punkt_2026,
    aes(x = Tillid, y = Prob),
    color = "#d93b1f", size = 4
  ) +
  geom_label(
    data = punkt_2026,
    aes(
      x = Tillid, y = Prob,
      label = paste0("2026 K4: ", round(Prob * 100, 1), " %\n(Tillid K3: ", round(Tillid, 2), ")")
    ),
    nudge_x = -1.5, nudge_y = 0.08, hjust = 1,
    size = 3.4, fontface = "bold", color = "#d93b1f", fill = "white"
  ) +
  
  # Akser (uden behov for ekstra pakker)
  scale_y_continuous(
    breaks = seq(0, 1, by = 0.25),
    labels = function(x) paste0(x * 100, " %"),
    name = "Sandsynlighed for positiv vækst"
  ) +
  
  # Ensartet tema med resten af OLA 3
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "#4d4d4d"),
    plot.caption = element_text(hjust = 1, face = "italic", color = "darkgray"),
    panel.grid.minor = element_blank()
  ) +
  labs(
    title = "Lav forbrugertillid giver kun 28,4 % chance for vækst i julehandlen 2026",
    subtitle = "Logistisk regression på 136 historiske kvartaler (1992–2025). De grå prikker viser faktisk fald (0 %) eller vækst (100 %)",
    x = "Forbrugertillid (forrige kvartal)",
    caption = "Kilde: Danmarks Statistik (FORV1 & NKN1) og egne beregninger"
  )

print(graf_skurve)

# ==============================================================================
# Visualisering Heatmap
# ==============================================================================
# Klargør data fra matrix_validering til et format ggplot forstår
conf_df <- as.data.frame(matrix_validering)
colnames(conf_df) <- c("Faktisk", "Forudsagt", "Antal")

# Ret tekst-labels for tydelighed
conf_df$Faktisk <- ifelse(conf_df$Faktisk == 1, "1 (Vækst)", "0 (Fald)")
conf_df$Forudsagt <- ifelse(conf_df$Forudsagt == 1, "1 (Forudsagte vækst)", "0 (Forudsagte fald)")

# Heatmap af Confusion Matrix
graf_heatmap <- ggplot(conf_df, aes(x = Forudsagt, y = Faktisk, fill = Antal)) +
  geom_tile(color = "white", linewidth = 1) +
  
  # Sæt tallene ind i midten af boksene
  geom_text(aes(label = Antal), size = 8, color = "white", fontface = "bold") +
  
  # Farveskala fra lys blå til mørk blå baseret på antallet
  scale_fill_gradient(low = "#85cbe6", high = "#13668a") +
  
  theme_minimal() +
  theme(panel.grid = element_blank(), legend.position = "none") +
  labs(
    title = "Validering af Logistisk Model (Confusion Matrix)",
    subtitle = "Sammenligning af modellens gæt og Nationalregnskabets facit (1992-2025)",
    x = "Hvad modellen forudsagte",
    y = "Hvad der faktisk skete"
  )

print(graf_heatmap)

# ==============================================================================
# Tidslinje: Forudsagt sandsynlighed vs. virkeligheden
# ==============================================================================
train_data$Dato <- make_date(train_data$Aar, (train_data$Kvartal - 1) * 3 + 1, 1)

graf_tidslinje <- ggplot(train_data, aes(x = Dato)) +
  
  # Dæmpede baggrundssøjler for faktisk udfald (rød = fald, grøn = vækst)
  geom_col(aes(y = 100, fill = as.factor(Positiv_Vaekst)), width = 92, alpha = 0.25) +
  
  # 50 %-beslutningsgrænse
  geom_hline(yintercept = 50, linetype = "dashed", color = "grey40", linewidth = 0.6) +
  annotate(
    "text", x = min(train_data$Dato), y = 54,
    label = "Beslutningsgrænse (50 %)", hjust = 0, size = 3.2,
    color = "grey35", fontface = "italic"
  ) +
  
  # Sort linje: Modellens forudsagte sandsynlighed for vækst
  geom_line(aes(y = Forudsagt_Sandsynlighed * 100, color = "Forudsagt sandsynlighed"),
            linewidth = 1) +
  
  # Akser
  scale_x_date(date_labels = "%Y", date_breaks = "3 years", expand = c(0.01, 0)) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 25),
    labels = function(x) paste0(x, " %"),
    name = "Forudsagt sandsynlighed for vækst"
  ) +
  
  # Farver der matcher resten af rapporten
  scale_fill_manual(
    values = c("0" = "#d93b1f", "1" = "#2e8b57"),
    labels = c("Faktisk fald (0)", "Faktisk vækst (1)"),
    name = "Virkeligheden:"
  ) +
  scale_color_manual(
    values = c("Forudsagt sandsynlighed" = "#1f2933"),
    name = NULL
  ) +
  
  # Ensartet tema med resten af OLA 3
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "#4d4d4d"),
    plot.caption = element_text(hjust = 1, face = "italic", color = "darkgray"),
    legend.position = "bottom",
    legend.box = "horizontal",
    panel.grid.minor = element_blank()
  ) +
  labs(
    title = "Modellen fanger de store kriser, men ligger oftest over 50 %-grænsen",
    subtitle = "Sort linje viser modellens forudsagte vækstsandsynlighed op imod de faktiske kvartaler (1992–2025)",
    x = "År",
    caption = "Kilde: Danmarks Statistik (FORV1 & NKN1) og egne beregninger"
  )

print(graf_tidslinje)
