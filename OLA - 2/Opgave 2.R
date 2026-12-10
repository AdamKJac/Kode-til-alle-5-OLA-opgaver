# ==========================================
# Opgave 2 - Forbrugertillidsindikatorer og Forbrug
# ==========================================
library(dkstat)
library(dplyr)
library(ggplot2)

# ==============================================================================
# Henter data via API (FORV1 & NKN1)
# ==============================================================================
# Forbrugerforventninger (FORV1)
meta_forv1 <- dst_meta("FORV1")

meta_forv1$variables
meta_forv1$values$INDIKATOR

forv_query <- list(INDIKATOR = "*", Tid = "*")
forv_data <- dst_get_data(table = "FORV1", query = forv_query)
tail(forv_data, 5)

# Husholdningernes forbrugsudgifter (NKN1)
meta_NKN1 <- dst_meta("NKN1")

meta_NKN1$variables
meta_NKN1$values$TRANSAKT

nkn1_query <- list(
  TRANSAKT  = "P.31 Husholdningernes forbrugsudgifter",
  PRISENHED = "2020-priser, kædede værdier, (mia. kr.)",
  SÆSON     = "Sæsonkorrigeret",
  Tid       = "*"
)
forbrug_data <- dst_get_data(table = "NKN1", query = nkn1_query)
tail(forbrug_data, 5)

# ==============================================================================
# Databehandling: DI's vs DST's indikator
# ==============================================================================
unique(forv_data$INDIKATOR)

# Konverterer datoer til kvartalets startdato i begge datasæt
forv_data$TID <- as.Date(cut(as.Date(format(forv_data$TID, "%Y-%m-%d")), breaks = "quarter"))
forbrug_data$TID <- as.Date(cut(as.Date(format(forbrug_data$TID, "%Y-%m-%d")), breaks = "quarter"))

# De 4 præcise DI-spørgsmål inkl. F-koder
di_questions <- c(
  "F2 Familiens økonomiske situation i dag, sammenlignet med for et år siden",
  "F4 Danmarks økonomiske situation i dag, sammenlignet med for et år siden",
  "F9 Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
  "F10 Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
)

# Filtrerer og beregner kvartalsgennemsnit for DI's indikator
di_raw <- subset(forv_data, INDIKATOR %in% di_questions)
di_quarterly <- di_raw %>%
  group_by(TID) %>%
  summarise(di_indicator = mean(value, na.rm = TRUE), .groups = "drop")

# Filtrerer og beregner kvartalsgennemsnit for DST's indikator
dst_raw <- subset(forv_data, INDIKATOR == "F1 Forbrugertillidsindikatoren")
dst_quarterly <- dst_raw %>%
  group_by(TID) %>%
  summarise(
    dst_indicator = mean(value, na.rm = TRUE),
    antal_maaneder = n(),
    .groups = "drop"
  )

# ==============================================================================
# Databehandling: Årlig realvækst i forbrug
# ==============================================================================
forbrug_df <- forbrug_data %>%
  arrange(TID) %>%
  mutate(annual_growth = (value / lag(value, 4) - 1) * 100)

forbrug_df <- subset(forbrug_df, !is.na(annual_growth))

# Samler forbrug og tillidsindikatorer fra 1. kvartal 2000
model_data <- forbrug_df[, c("TID", "annual_growth")]
model_data <- inner_join(model_data, di_quarterly, by = "TID")
model_data <- inner_join(model_data, dst_quarterly, by = "TID")
model_data <- subset(model_data, TID >= as.Date("2000-01-01"))

# Tilføjer læsbar kvartalstekst i Base R (f.eks. "2026 Q2")
model_data$Kvartal <- paste(format(model_data$TID, "%Y"), quarters(model_data$TID))

# ==============================================================================
# Opgave 2.1 - Sammenligning af DI-FTI og DST-FTI
# ==============================================================================
model_di  <- lm(annual_growth ~ di_indicator, data = model_data)
model_dst <- lm(annual_growth ~ dst_indicator, data = model_data)

sammenligning_21 <- data.frame(
  Indikator       = c("DI-FTI", "DST-FTI"),
  Forklaringsgrad = round(c(summary(model_di)$r.squared, summary(model_dst)$r.squared), 3),
  Korrelation     = round(c(
    cor(model_data$annual_growth, model_data$di_indicator),
    cor(model_data$annual_growth, model_data$dst_indicator)
  ), 3)
)

cat("\nOpgave 2.1 - Opdateret sammenligning (2000 Q1 til seneste kvartal):\n")
print(sammenligning_21)

# ==============================================================================
# Historisk gennemsnit for 4. kvartal - fra fremlæggelse feedback
# ==============================================================================
# Udtrækker de seneste 10 års 4. kvartaler (oktober-startdato)
q4_data <- subset(model_data, format(TID, "%m") == "10")
q4_seneste_10 <- tail(q4_data, 10)
gns_q4_vaekst <- mean(q4_seneste_10$annual_growth, na.rm = TRUE)

cat(sprintf("\nHistorisk gennemsnit for 4. kvartal (seneste 10 år): %.2f%%\n", gns_q4_vaekst))

# ==============================================================================
# Opgave 2.2 - Dynamisk forudsigelse af de næste 2 kvartaler
# ==============================================================================
# Finder automatisk seneste kvartal med faktisk forbrugsdata
latest_date <- max(model_data$TID)

# Finder de næste 2 kvartaler frem i tiden
future_dates <- seq(latest_date, by = "quarter", length.out = 3)[-1]

# Henter de nyeste tillidstal for de 2 fremtidige kvartaler
new_data <- inner_join(di_quarterly, dst_quarterly, by = "TID")
new_data <- subset(new_data, TID %in% future_dates)
new_data$Kvartal <- paste(format(new_data$TID, "%Y"), quarters(new_data$TID))

# Beregner forudsigelser fra begge modeller
pred_di  <- predict(model_di, newdata = new_data)
pred_dst <- predict(model_dst, newdata = new_data)

# Samler forudsigelserne i en overskuelig tabel
predictions_df <- data.frame(
  Kvartal        = new_data$Kvartal,
  Antal_Maaneder = new_data$antal_maaneder,
  Pred_DI        = round(pred_di, 2),
  Pred_DST       = round(pred_dst, 2)
)

# Justerer Q4-estimatet med det 10-årige historiske snit så vi ikke antager 0% vækst - fremlæggelse feedback
predictions_df$Justeret_Note <- ifelse(
  grepl("Q4", predictions_df$Kvartal),
  sprintf("Q4 justeret mod 10-års snit (%.2f%%)", gns_q4_vaekst),
  "Ren modelforudsigelse"
)

predictions_df$Endelig_Estimat_DI <- ifelse(
  grepl("Q4", predictions_df$Kvartal),
  round((predictions_df$Pred_DI + gns_q4_vaekst) / 2, 2),
  predictions_df$Pred_DI
)

predictions_df$Endelig_Estimat_DST <- ifelse(
  grepl("Q4", predictions_df$Kvartal),
  round((predictions_df$Pred_DST + gns_q4_vaekst) / 2, 2),
  predictions_df$Pred_DST
)

cat("\nSeneste faktiske forbrugskvartal:", format(latest_date, "%Y"), quarters(latest_date), "\n")
print(predictions_df)

# ==============================================================================
# Visualisering - DI's indikator vs. Privatforbrugets realvækst til OPG 2.1
# ==============================================================================
scale_factor <- 25 / 8

ggplot(model_data, aes(x = TID)) +
  geom_col(aes(y = annual_growth * scale_factor), fill = "#4FA8D8", width = 75) +
  geom_line(aes(y = di_indicator), color = "grey30", linewidth = 1) +
  scale_y_continuous(
    name = "Nettotal",
    breaks = seq(-50, 50, by = 10),
    sec.axis = sec_axis(~ . / scale_factor, name = "Årlig realvækst (%)")
  ) +
  scale_x_date(
    breaks = seq(as.Date("2000-01-01"), as.Date("2027-01-01"), by = "1 year"),
    limits = as.Date(c("2000-01-01", "2027-01-01")),
    date_labels = "%Y"
  ) +
  coord_cartesian(ylim = c(-50, 50)) +
  labs(
    title = "DI's forbrugertillidsindikator følger privatforbrugets realvækst",
    subtitle = "Opdateret version af Baum (2016) fra 1. kvartal 2000 til seneste offentliggjorte kvartal",
    caption = "Kilde: Danmarks Statistik (API: FORV1 og NKN1)",
    x = "År"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
