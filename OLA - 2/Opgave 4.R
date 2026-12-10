# ==============================================================================
# Indlæsning af nødvendige pakker
# ==============================================================================
library(dkstat)
library(dplyr)
library(ggplot2)
library(scales)
library(tidyr)

# ==============================================================================
# Opgave 4.1 - Illustration af forbrugertillid
# ==============================================================================
meta_forv1 <- dst_meta("FORV1")
meta_forv1$variables
meta_forv1$values$INDIKATOR

query_opg1 <- list(
  INDIKATOR = "Forbrugertillidsindikatoren",
  Tid = "*"
)
forv1_data <- dst_get_data(table = "FORV1", query = query_opg1)

forv1_data$TID <- as.Date(format(forv1_data$TID, "%Y-%m-%d"))
forv1_1996 <- forv1_data %>%
  filter(TID >= as.Date("1996-01-01"))

# Filtrer data fra 1996 og frem og omregner til kvartal
ftillid_ts <- ts(forv1_1996$value, start = c(1996, 1), frequency = 12) 
ftillid_kvartal <- aggregate(ftillid_ts, nfrequency = 4) / 3

# Konvertere tidsserien til en dataframe
df_plot <- data.frame(
  Tid = as.numeric(time(ftillid_kvartal)), 
  Vaerdi = as.numeric(ftillid_kvartal))

# Vi isolerer rækkerne med henholdsvis den højeste og laveste værdi
df_max <- df_plot %>% filter(Vaerdi == max(Vaerdi, na.rm = TRUE))
df_min <- df_plot %>% filter(Vaerdi == min(Vaerdi, na.rm = TRUE))

# Bygger grafen
ggplot(df_plot, aes(x = Tid, y = Vaerdi)) +
  
# Tilføjer en vandret stiplet nul-linje for at vise balancepunktet
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size = 0.8) +
  
# Tegner selve dataen som en flot blå linje
  geom_line(color = "#0088cc", size = 1) + 
  
# Tilføjer et grønt punkt og en tekstlabel for den højeste værdi
  geom_point(data = df_max, color = "darkgreen", size = 3) +
  geom_text(data = df_max, aes(label = round(Vaerdi, 1)), 
            color = "darkgreen", vjust = -1.2, fontface = "bold") +
  
# Tilføjer et mørkerødt punkt og en tekstlabel for den laveste værdi
  geom_point(data = df_min, color = "darkred", size = 3) +
  geom_text(data = df_min, aes(label = round(Vaerdi, 1)), 
            color = "darkred", vjust = 2.2, fontface = "bold") +
  
# 'by = 2' i stedet for 'by = 4' for at få mærker hvert andet år
  scale_x_continuous(breaks = seq(1996, 2026, by = 2)) + 
  
# Gør baggrunden ren og fjerner det grå gitter
  theme_classic() + 
  
# Tilføjer læsevenlige titler og kilde
  labs(
    title = "Danskerne var mest optimistiske mellem 2005 & 2007 og mest pessimistiske mellem 2022 & 2023",
    subtitle = "Forbrugertillidsindikatoren (1996 - 2026)",
    x = "Årstal",
    y = "Forbrugertillid",
    caption = "Kilde: Danmarks Statistik (FORV1)"
  ) +
  
# 'axis.text.x' er tilføjet inde i dit eksisterende theme()
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1) # Roterer årstallene, så der er plads til dem
  )

# ==============================================================================
# Opgave 4.2 - Spørgsmål om større forbrugsgoder
# ==============================================================================
# Henter det specifikke spørgsmål
query_opg2 <- list(INDIKATOR = "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket", Tid = "*")
df_goder <- dst_get_data(table = "FORV1", query = query_opg2)
df_goder$TID <- as.Date(format(df_goder$TID, "%Y-%m-%d"))

# Filtrer for år 2000 og beregner gennemsnit
df_goder_2000 <- subset(df_goder, TID >= as.Date("2000-01-01"))
gns_goder <- mean(df_goder_2000$value, na.rm = TRUE)

cat(sprintf("\nGns. for 'Anskaffelse af større forbrugsgoder': %.2f\n", gns_goder))

# Graf over spørgsmålets udvikling
ggplot(df_goder_2000, aes(x = TID, y = value)) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed") +
  geom_line(color = "purple", linewidth = 0.8) +
  labs(
    title = "Købelysten for større forbrugsgoder ligger næsten aldrig over nulpunktet",
    subtitle = "Danskerne finder det altså sjældent fordelagtigt at købe større forbrugsgoder når de bliver spurgt",
    x = "År",
    y = "Nettotal",
    caption = "Kilde: Danmarks Statistik (FORV1) - Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket (2000–2026)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray")
  )

# ==============================================================================
# Opgave 4.3 - De 11 grupper af forbrug 2022 & 2025
# ==============================================================================
meta_forbrug <- dst_meta("NKHC021")
meta_forbrug$variables
meta_forbrug$values$PRISENHED

query_opg3 <- list(
  FORMAAAL = c("Fødevarer mv.", "Drikkevarer og tobak mv.", "Beklædning og fodtøj", "Boligbenyttelse", "Elektricitet, fjernvarme og andet brændsel", "Boligudstyr, husholdningstjenester mv.", "Medicin, lægeudgifter o.l.", "Køb af køretøjer", "Drift af køretøjer og transporttjenester", "Information og kommunikation", "Fritid, sport og kultur", "Undervisning", "Restauranter og hoteller", "Forsikring og finansielle tjenester", "Andre varer og tjenester"), 
  PRISENHED = "Løbende priser",
  SÆSON = "Sæsonkorrigeret",
  Tid = "*" 
)

df_forbrug <- dst_get_data(table = "NKHC021", query = query_opg3)

df_forbrug_2020 <- df_forbrug %>%
  filter(TID >= as.Date("2020-01-01"))

df_forbrug_bred <- tidyr::spread(df_forbrug_2020, key = TID, value = value)

#===============================================================================
# 2022
#===============================================================================
# Hvad brugte danskerne flest penge på i 2022?
df_forbrug_2022 <- df_forbrug_bred %>%
  mutate(
    gns_2022 = rowMeans(select(., `2022-01-01`, `2022-04-01`, `2022-07-01`, `2022-10-01`), na.rm = TRUE)
  ) %>%
  select(FORMAAAL, gns_2022) %>%
  arrange(desc(gns_2022))
head(df_forbrug_2022)

# Vi bruger 'head()' til at tage de 10 største formål (da datasættet allerede er sorteret)
plot_data_2022 <- head(df_forbrug_2022, 10)

ggplot(plot_data_2022, aes(x = reorder(FORMAAAL, gns_2022), y = gns_2022)) +
# Laver søjlerne (geom_col er lig geom_bar(stat = "identity"))
  geom_col(fill = "steelblue") +
  
# Vender grafen 90 grader, så formålene står på y-aksen og kan læses
  coord_flip() +
  
# Sætter gennemsnittet som tekst for enden af søjlen (afrundet til hele tal)
  geom_text(aes(label = round(gns_2022, 0)), hjust = -0.2, size = 3.5) +
  
  labs(
    title = "Danskerne brugte flest penge på Boligbenyttelse i 2022",
    subtitle = "Top 10 forbrugskategorier målt på gennemsnitligt kvartalsforbrug",
    x = "", 
    y = "Gennemsnitligt forbrug",
    caption = "Kilde: Danmarks Statistik"
  ) +
  theme_minimal() +
  theme(plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray")) +
  
# Udvider y-aksen en smule, så teksten for enden af søjlerne ikke bliver skåret af
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

#===============================================================================
# 2025
#===============================================================================
# Hvad brugte danskerne flest penge på i 2025?
df_forbrug_2025 <- df_forbrug_bred %>%
  mutate(
    # Vælger de 4 kvartaler for 2025 i stedet for 2022
    gns_2025 = rowMeans(select(., `2025-01-01`, `2025-04-01`, `2025-07-01`, `2025-10-01`), na.rm = TRUE)
  ) %>%
  select(FORMAAAL, gns_2025) %>%
  arrange(desc(gns_2025))

# Tjekker de øverste resultater for at se hvad der lå nummer 1 i 2025
head(df_forbrug_2025)

# Tager de 10 største formål
plot_data_2025 <- head(df_forbrug_2025, 10)

# Bygger grafen med de nye 2025-variabler
ggplot(plot_data_2025, aes(x = reorder(FORMAAAL, gns_2025), y = gns_2025)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  geom_text(aes(label = round(gns_2025, 0)), hjust = -0.2, size = 3.5) +
  labs(
    title = "Danskerne brugte flest penge på Boligbenyttelse i 2025", 
    subtitle = "Top 10 forbrugskategorier målt på gennemsnitligt kvartalsforbrug",
    x = "", 
    y = "Gennemsnitligt forbrug",
    caption = "Kilde: Danmarks Statistik"
  ) +
  theme_minimal() +
  theme(plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

#===============================================================================
# Sammenligning af 2020 med 2026
#===============================================================================
# Hvilken gruppe steg mest fra 2020 til 2026? - Sammenligner 1. kvartal 2020 med 3. kvartal 2026
df_forbrug_vaekst <- df_forbrug_bred %>%
  mutate(
    vaekst_pct = ((`2026-07-01` - `2020-01-01`) / `2020-01-01`) * 100
  ) %>%
  select(FORMAAAL, vaekst_pct) %>%
  arrange(desc(vaekst_pct))

head(df_forbrug_vaekst)

# Vi tager de 10 formål med højest vækst
plot_data_vaekst <- head(df_forbrug_vaekst, 10)

ggplot(plot_data_vaekst, aes(x = reorder(FORMAAAL, vaekst_pct), y = vaekst_pct)) +
# Tegner "pinden"
  geom_segment(aes(x = reorder(FORMAAAL, vaekst_pct), xend = FORMAAAL, 
                   y = 0, yend = vaekst_pct), color = "gray", linewidth = 1) +
  
# Tegner "slikkepinden" (prikken for enden)
  geom_point(color = "darkgreen", size = 4) +
  
# Vender grafen vandret
  coord_flip() +
  
# Sætter procenterne på for enden, afrundet til 1 decimal med et %-tegn
  geom_text(aes(label = paste0(round(vaekst_pct, 1), "%")), 
            hjust = -0.5, fontface = "bold") +
  
  labs(
    title = "Forbrugsgruppen Restauranter og hoteller er steget mest igennem perioden",
    subtitle = "Procentvis vækst fra 1. kvartal 2020 til 3. kvartal 2026",
    x = "",
    y = "Vækst i procent (%)",
    caption = "Kilde: Danmarks Statistik"
  ) +
  theme_minimal() +
  theme(plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

# ==============================================================================
# Opgave 4.4 - Regression med vækstrater
# ==============================================================================
# Henter DI's 4 spørgsmål fra FORV1 (DST og forbrug er allerede hentet)
query_opg4 <- list(
  INDIKATOR = c(
    "Familiens økonomiske situation i dag, sammenlignet med for et år siden",
    "Danmarks økonomiske situation i dag, sammenlignet med for et år siden",
    "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
    "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
  ),
  Tid = "*"
)
forv1_data_DI <- dst_get_data(table = "FORV1", query = query_opg4)

# Klargør DST's forbrugertillid (kvartalsgennemsnit fra år 2000)

# Konverterer månedlige datoer til kvartalets startdato
dst_temp <- forv1_data
dst_temp$TID <- as.Date(cut(as.Date(format(dst_temp$TID, "%Y-%m-%d")), breaks = "quarter"))

# Filtrerer fra 1. kvartal 2000 og frem
dst_temp <- subset(dst_temp, TID >= as.Date("2000-01-01"))

# Beregner kvartalsgennemsnit og omdøber kolonnen
df_DST_tillid <- aggregate(value ~ TID, data = dst_temp, FUN = mean, na.rm = TRUE)
names(df_DST_tillid)[2] <- "DST_tillid"

# Klargør DI's forbrugertillid (kvartalsgennemsnit fra år 2000)

di_temp <- forv1_data_DI
di_temp$TID <- as.Date(cut(as.Date(format(di_temp$TID, "%Y-%m-%d")), breaks = "quarter"))
di_temp <- subset(di_temp, TID >= as.Date("2000-01-01"))

df_DI_tillid <- aggregate(value ~ TID, data = di_temp, FUN = mean, na.rm = TRUE)
names(df_DI_tillid)[2] <- "DI_tillid"


# Klargør forbrugsdata og samler alt i én dataframe

# Kopierer df_forbrug, sikrer kvartalsdato og filtrerer fra år 2000
forbrug_temp <- df_forbrug
forbrug_temp$TID <- as.Date(cut(as.Date(format(forbrug_temp$TID, "%Y-%m-%d")), breaks = "quarter"))
forbrug_temp <- subset(forbrug_temp, TID >= as.Date("2000-01-01"))

# Beholder kun de 3 nødvendige kolonner og gør tabellen bred (én kolonne pr. gruppe)
forbrug_temp <- forbrug_temp[, c("TID", "FORMAAAL", "value")]
df_forbrug_bred <- pivot_wider(forbrug_temp, names_from = FORMAAAL, values_from = value)

# Samler forbrug, DST-tillid og DI-tillid på datokolonnen (TID)
df_samlet <- merge(df_forbrug_bred, df_DST_tillid, by = "TID")
df_samlet <- merge(df_samlet, df_DI_tillid, by = "TID")

# Sorterer kronologisk efter dato
df_samlet <- df_samlet[order(df_samlet$TID), ]


# Beregner årlig procentvis vækst for alle 15 forbrugsgrupper på forhånd

# Finder automatisk navnene på de 15 forbrugsgrupper
forbrugsgrupper <- setdiff(names(df_samlet), c("TID", "DST_tillid", "DI_tillid"))

# Laver en kopi af df_samlet til vækstraterne
df_vaekst <- df_samlet
n <- nrow(df_vaekst)

# Erstatter kronebeløbene med årlig procentvis vækst (år-til-år over 4 kvartaler)
for (kategori in forbrugsgrupper) {
  vaerdier <- df_samlet[[kategori]]
  df_vaekst[[kategori]] <- c(rep(NA, 4), (vaerdier[5:n] - vaerdier[1:(n - 4)]) / vaerdier[1:(n - 4)] * 100)
}

# Nu kan du tjekke dine vækstrater direkte i en tabel, før du kører regressionerne
head(df_vaekst)


# Kører et For-loop på de 30 lineære regressioner og gemmer summary i 2 lister

summary_DST <- list()
summary_DI  <- list()

for (kategori in forbrugsgrupper) {
  y_vaekst <- df_vaekst[[kategori]]
  
  model_dst <- lm(y_vaekst ~ DST_tillid, data = df_vaekst)
  model_di  <- lm(y_vaekst ~ DI_tillid,  data = df_vaekst)
  
  summary_DST[[kategori]] <- summary(model_dst)
  summary_DI[[kategori]]  <- summary(model_di)
}


# Samler R2, Estimate (fortegn) og P-værdi i én samlet tabel

res_dst <- data.frame(
  Kategori  = names(summary_DST),
  Indikator = "Danmarks Statistik",
  R_squared = sapply(summary_DST, function(x) x$r.squared),
  Estimate  = sapply(summary_DST, function(x) x$coefficients[2, 1]),
  P_value   = sapply(summary_DST, function(x) x$coefficients[2, 4]),
  row.names = NULL
)

res_di <- data.frame(
  Kategori  = names(summary_DI),
  Indikator = "Dansk Industri",
  R_squared = sapply(summary_DI, function(x) x$r.squared),
  Estimate  = sapply(summary_DI, function(x) x$coefficients[2, 1]),
  P_value   = sapply(summary_DI, function(x) x$coefficients[2, 4]),
  row.names = NULL
)

resultater <- rbind(res_dst, res_di)
print(resultater)


# ==============================================================================
# Viser et overblik over alle 15 forbrugsgrupper
# ==============================================================================
ggplot(resultater, aes(x = Indikator, y = R_squared, fill = Indikator)) +
  geom_col() +
  geom_text(
    aes(label = label_percent(accuracy = 0.1)(R_squared)),
    vjust = -0.3, size = 3, fontface = "bold"
  ) +
  facet_wrap(~ Kategori, ncol = 3) +
  scale_y_continuous(labels = label_percent(), expand = expansion(mult = c(0, 0.2))) +
  scale_fill_manual(values = c("Danmarks Statistik" = "steelblue", "Dansk Industri" = "darkorange")) +
  labs(
    title = "Dansk Industris tillidsindikator forklarer mest på de signifikante forbrugsgrupper",
    x = NULL,
    y = "Forklaringsgrad (R2)",
    caption = "Kilde: Danmarks Statistik (FORV1 og NKHC021) & Dansk Industri",
    fill = "Model"
  ) +
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray"),
    axis.text.x = element_blank(),
    strip.text = element_text(size = 8, face = "bold")
  )

# ==============================================================================
# Filtrering: Så vi kun har signifikante (p < 0.05) med positivt fortegn (Estimate > 0)
# ==============================================================================
signifikante_resultater <- subset(resultater, P_value < 0.05 & Estimate > 0)
signifikante_resultater <- signifikante_resultater[order(-signifikante_resultater$R_squared), ]

cat("\nSignifikante forbrugsgrupper (p < 0.05) med positivt fortegn:\n")
print(signifikante_resultater)

# ==============================================================================
# Viser top 3 mest signifikante forbrugsgrupper (DI's indikator)
# ==============================================================================
# Finder de 3 forbrugsgrupper med højest R2 blandt de signifikante resultater
top3_kategorier <- head(unique(signifikante_resultater$Kategori), 3)

# Filtrerer så vi kun beholder disse 3 kategorier (for både DST og DI)
top3_data <- subset(signifikante_resultater, Kategori %in% top3_kategorier)

ggplot(top3_data, aes(x = Indikator, y = R_squared, fill = Indikator)) +
  geom_col(position = "dodge") +
  geom_text(
    aes(label = label_percent(accuracy = 0.1)(R_squared)),
    vjust = -0.3, size = 4, fontface = "bold"
  ) +
  facet_wrap(~ Kategori, ncol = 3) +
  scale_y_continuous(
    labels = label_percent(),
    expand = expansion(mult = c(0, 0.2))
  ) +
  scale_fill_manual(values = c("Danmarks Statistik" = "steelblue", "Dansk Industri" = "darkorange")) +
  labs(
    title = "Dansk Industris indikator klarer sig bedst i alle de tre mest signifikante forbrugsgrupper",
    subtitle = "Kun grupper med statistisk signifikans (p < 0,05) og positivt fortegn",
    x = NULL,
    y = "Forklaringsgrad (R2)",
    fill = "Tillidsindikator",
    caption = "Kilde: Danmarks Statistik & Dansk Industri"
  ) +
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray"),
    axis.text.x = element_text(size = 10),
    strip.text = element_text(size = 10, face = "bold"),
    legend.position = "bottom"
  )
