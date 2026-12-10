# ==============================================================================
# OPGAVE 2: PRINCIPAL COMPONENT REGRESSION (PCR)
# ==============================================================================
library(pls)
library(ggplot2)
library(dplyr)
library(tidyr)
library(lubridate)

# Kører PCR-modellen baseret på metoden fra dit billede.
# Punktumet '.' betyder at vi forudsiger Vaekst_YOY ud fra ALLE de 11 spørgsmål i 'multipel_model_datal' fra opgave 1.5
pcr.fit <- pcr(Vaekst_YOY_procent ~ ., 
               data = multipel_model_data, 
               scale = TRUE, 
               validation = "CV")

# Vis et summary (her kigger du efter hvor meget varians, der forklares af '1 comps')
summary(pcr.fit)

# Udtræk loadings præcis som vist i dit billede
loadings.pcr.fit <- pcr.fit$loadings

# Beregner vægtene (kvadrerede loadings) for den FØRSTE principal component (Comp 1)
# På billedet bruges [1:5]^2 fordi de har 5 spørgsmål. Vi bruger [, 1]^2 for at få alle 11 spørgsmål for den første komponent.
w.indicators.1 <- loadings.pcr.fit[, 1]^2

# Tjekker at summen er (tæt på) 1, ligesom i din vedhæftede formel
sum(w.indicators.1)

# ==============================================================================
# Visualisering af hvor meget comp forklaer af x & y
# ==============================================================================
# Træker kumulativ forklaret varians automatisk fra modellen
# explvar() giver hver komponents % for X. cumsum() lægger dem løbende sammen (kumulativt).
x_varians <- cumsum(explvar(pcr.fit))

# R2() giver forklaringsgraden for Y. Vi fjerner model 0 ([-1]) og ganger med 100 for at få %.
y_varians <- drop(R2(pcr.fit, estimate = "train")$val)[-1] * 100

# Samler det i et datasæt dynamisk
pcr_varians_data <- data.frame(
  Komponent = 1:length(x_varians),
  X_Forklaret = as.numeric(x_varians),
  Y_Forklaret = as.numeric(y_varians)
)

# Byger grafen (Præcis samme kode som før)
graf_pcr <- ggplot(data = pcr_varians_data, aes(x = Komponent)) +
  
  # Grå kurve: Forklaring af spørgsmålene (X) + tal over punkterne
  geom_line(aes(y = X_Forklaret, color = "Forklaring af spørgsmål (X)"), linewidth = 1) +
  geom_point(aes(y = X_Forklaret, color = "Forklaring af spørgsmål (X)"), size = 3) +
  geom_text(aes(y = X_Forklaret, label = paste0(round(X_Forklaret, 1), "%")),
            vjust = -1.1, size = 3.2, color = "#5c5c5c", fontface = "bold") +
  
  # Blå kurve: Forklaring af privatforbrugets vækst (Y) + tal under punkterne
  geom_line(aes(y = Y_Forklaret, color = "Forklaring af forbrugsvækst (Y)"), linewidth = 1) +
  geom_point(aes(y = Y_Forklaret, color = "Forklaring af forbrugsvækst (Y)"), size = 3) +
  geom_text(aes(y = Y_Forklaret, label = paste0(round(Y_Forklaret, 1), "%")),
            vjust = 1.9, size = 3.2, color = "#1fa3d9", fontface = "bold") +
  
  # Akser med ekstra luft i toppen til 100%-labelen
  scale_x_continuous(breaks = 1:length(x_varians), name = "Antal hovedkomponenter") +
  scale_y_continuous(
    limits = c(0, 112),
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, " %"),
    name = "Kumulativ forklaret varians (%)"
  ) +
  
  scale_color_manual(values = c(
    "Forklaring af spørgsmål (X)" = "#5c5c5c",
    "Forklaring af forbrugsvækst (Y)" = "#1fa3d9"
  )) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "#4d4d4d"),
    plot.caption = element_text(hjust = 1, face = "italic", color = "darkgray"),
    legend.position = "bottom",
    legend.title = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  labs(
    title = "De første 2 hovedkomponenter fanger det meste, derefter flader forbrugsvæksten ud",
    subtitle = "Kumulativ forklaret varians for de 11 spørgsmål (X) og privatforbrugets realvækst (Y)",
    caption = "Kilde: Danmarks Statistik (FORV1 & NKN1) og egne beregninger"
  )

print(graf_pcr)

# ==============================================================================
# OPGAVE 2.2: IDENTIFICER DE VIGTIGSTE INDIKATORER
# ==============================================================================
# Sortér vægtene for at se, hvilke 3 spørgsmål der vægter højest i den vigtigste komponent
vigtigste_spm <- sort(w.indicators.1, decreasing = TRUE)[1:3]

cat("\n--- DE 3 VIGTIGSTE SPØRGSMÅL I PCR-MODELLEN ---\n")
print(vigtigste_spm)

# ==============================================================================
# Visualisering af hvor meget hvert spørgsmål vægter i comp 1
# ==============================================================================
# Samler vægtene i et datasæt dynamisk
pcr_vaegte_df <- data.frame(
  Spoergsmaal = names(w.indicators.1),
  Vaegt = as.numeric(w.indicators.1)
)

# Omregner de rå vægte til relative procenter (så de i alt giver 100 %)
pcr_vaegte_df <- pcr_vaegte_df %>%
  mutate(Procent = (abs(Vaegt) / sum(abs(Vaegt))) * 100)

# Byger søjlediagrammet med tekst
graf_vaegte <- ggplot(data = pcr_vaegte_df, 
                      aes(x = reorder(Spoergsmaal, Procent), y = Procent)) +
  
  # Blå søjler
  geom_col(fill = "#1fa3d9", width = 0.7, alpha = 0.9) +
  
  # Tilføj selve procentsatsen for enden af søjlen (f.eks. "14.2 %")
  geom_text(aes(label = sprintf("%.1f %%", Procent)), 
            hjust = -0.2, size = 4, color = "black") +
  
  # Vend grafen på siden
  coord_flip() +
  
  # Udvid x-aksen (som nu er i bunden pga. coord_flip) en smule, 
  # så teksten ikke bliver skåret over af billedets kant
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  
  # Pænt tema og layout
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 10, color = "black"),
    plot.title = element_text(face = "bold")
  ) +
  
  # Titler og aksetekster
  labs(
    title = "Hvilke spørgsmål driver PCR-modellen mest?",
    subtitle = "Relativ procentvis vægtning af spørgsmålene i 1. hovedkomponent",
    x = "Spørgsmål fra Danmarks Statistik",
    y = "Spørgsmålets relative vægt (%)"
  )

# Vis grafen
print(graf_vaegte)

# ==============================================================================
# OPGAVE 2.3: DYNAMISK FORUDSIGELSE MED PCR-MODELLEN
# ==============================================================================
# Sortér forventningsdata kronologisk for at være sikker på, at det nyeste ligger i bunden
forv1_kvartal <- forv1_kvartal[order(forv1_kvartal$TID), ]

# Træker de 2 nyeste kvartaler ud
nye_forventninger_pcr <- tail(forv1_kvartal, 2)
aktuelle_kvartaler <- nye_forventninger_pcr$TID

cat("\n--- DYNAMISK FORUDSIGELSE MED PCR ---\n")
cat("Koden har fundet forventningsdata for:", paste(aktuelle_kvartaler, collapse = " og "), "\n\n")

# Lav forudsigelsen for begge kvartaler
if(nrow(nye_forventninger_pcr) > 0) {
  # Forudsigelsen baseres udelukkende på 1. komponent (ncomp = 1)
  forudsigelse_pcr <- predict(pcr.fit, newdata = nye_forventninger_pcr, ncomp = 1)
  
  # Kør et loop, der udskriver en pæn sætning for hvert af de to kvartaler
  for (i in 1:nrow(nye_forventninger_pcr)) {
    kvartal <- nye_forventninger_pcr$TID[i]
    vaekst <- round(forudsigelse_pcr[i], 2)
    cat("PCR-modellens forudsigelse af realvækst for", kvartal, "(Comp 1):", vaekst, "%\n")
  }
} else {
  cat("Advarsel: Der skete en fejl. Fandt ingen forventningsdata i datasættet.\n")
}

# =========================================================================================
# Visualisering af vores forudsigelser for forbruget sammenlignet med det faktiske forbrug
# =========================================================================================
# Byg et dynamisk datasæt til grafen. Vi antager her, at dit trænede datasæt med både vækst og spørgsmål hedder 'samlet_analyse_data'
plot_data_pcr <- samlet_analyse_data %>%
  mutate(
    Aar = as.numeric(substr(TID_kvartal, 1, 4)),
    Kvartal_num = as.numeric(substr(TID_kvartal, 6, 6)),
    Dato = make_date(Aar, (Kvartal_num - 1) * 3 + 1, 1),
    PCR_Forudsigelse = as.numeric(predict(pcr.fit, newdata = multipel_model_data, ncomp = 1))
  )

# Bygger selve grafen
graf_pcr_sammenligning <- ggplot(data = plot_data_pcr, aes(x = Dato)) +
  
  # Blå søjler: Faktisk årlig realvækst i privatforbruget
  geom_col(aes(y = Vaekst_YOY_procent, fill = "Faktisk realvækst i privatforbruget"), 
           alpha = 0.65, width = 70) +
  
  # Diskret stiplet nullinje for at adskille vækst og fald
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40", linewidth = 0.5) +
  
  # Rød linje: PCR-modellens forudsigelse (1. hovedkomponent)
  geom_line(aes(y = PCR_Forudsigelse, color = "PCR-modellens forudsigelse (1. komponent)"), 
            linewidth = 1.1) +
  
  # Akser
  scale_x_date(date_labels = "%Y", date_breaks = "2 years", expand = c(0.01, 0)) +
  scale_y_continuous(
    name = "Årlig realvækst (%)",
    labels = function(x) paste0(x, " %")
  ) +
  
  # Farver
  scale_fill_manual(values = c("Faktisk realvækst i privatforbruget" = "#1fa3d9")) +
  scale_color_manual(values = c("PCR-modellens forudsigelse (1. komponent)" = "#d93b1f")) +
  
  # Ensartet tema med resten af OLA 3
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "#4d4d4d"),
    plot.caption = element_text(hjust = 1, face = "italic", color = "darkgray"),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.box = "horizontal",
    panel.grid.minor = element_blank()
  ) +
  labs(
    title = "PCR-modellen følger hovedretningen, men undervurderer forbruget efter 2024",
    subtitle = "Faktisk årlig realvækst i privatforbruget vs. PCR-modellens historiske forudsigelser (2000–2026)",
    x = "År",
    caption = "Kilde: Danmarks Statistik (FORV1 & NKN1) og egne beregninger"
  )

print(graf_pcr_sammenligning)

# ==============================================================================
# OPGAVE 2.3D: SØJLEDIAGRAM FOR K3 & K4 2026
# ==============================================================================
# Byger et lille datasæt specifikt til de nye kvartaler
fremtid_plot_data <- data.frame(
  Kvartal = nye_forventninger_pcr$TID,
  Forudsagt = as.numeric(forudsigelse_pcr)
)

# Tjekker om den faktiske vækst allerede findes i datasættet (ellers sættes den til NA)
if("Vaekst_YOY_procent" %in% names(nye_forventninger_pcr)) {
  fremtid_plot_data$Faktisk <- nye_forventninger_pcr$Vaekst_YOY_procent
} else {
  fremtid_plot_data$Faktisk <- NA 
}

# Omstrukturer data til to søjler (Faktisk og Forudsagt)
plot_data_long <- fremtid_plot_data %>%
  pivot_longer(cols = c(Faktisk, Forudsagt), names_to = "Type", values_to = "Vaekst")

# Byger grafen
graf_k3_k4 <- ggplot(data = plot_data_long, aes(x = Kvartal, y = Vaekst, fill = Type)) +
  
  # position_dodge(preserve = "single") sikrer, at de røde søjler beholder deres 
  # rigtige bredde, selvom de blå søjler endnu mangler (fordi data er NA)
  geom_col(position = position_dodge(preserve = "single"), alpha = 0.9, color = "black", linewidth = 0.2) +
  
  # Farver
  scale_fill_manual(values = c("Faktisk" = "#1fa3d9", "Forudsagt" = "#d93b1f")) +
  
  # Pænt tema og layout
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    panel.grid.minor = element_blank(),
    plot.subtitle = element_text(color = "#5c5c5c", face = "italic")
  ) +
  labs(
    title = "Prognose vs. Virkelighed (Efterår 2026)",
    subtitle = "De faktiske vækstsøjler vises automatisk, når data frigives af Danmarks Statistik",
    x = "Kvartal",
    y = "Årlig realvækst (%)"
  )

# Udskriv grafen
print(graf_k3_k4)

# ==============================================================================
# OPGAVE 2.4: FAKTISK VÆKST I 2016 VS. DI's FORUDSIGELSE
# ==============================================================================
faktisk_vaekst_2016 <- privatforbrug_vaekst %>%
  # substr() udtrækker tegn 1 til 4 fra teksten (f.eks. "2016" fra "2016K1")
  filter(substr(TID_kvartal, 1, 4) == "2016") %>%
  summarise(
    Gns_Realvaekst_2016 = mean(Vaekst_YOY_procent, na.rm = TRUE)
  )

# Udskriv resultatet
cat("\n--- RESULTAT TIL OPGAVE 2.4 ---\n")
cat("Den gennemsnitlige faktiske YoY realvækst i forbruget i 2016 var:", 
    round(faktisk_vaekst_2016$Gns_Realvaekst_2016, 2), "%\n")
