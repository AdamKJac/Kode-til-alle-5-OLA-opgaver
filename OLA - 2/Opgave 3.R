# ==============================================================================
# Opgave 3 - Forudsigelser, residualer og forklaringsgrad
# ==============================================================================
library(dkstat)
library(dplyr)
library(ggplot2)

# ==============================================================================
# Henter data dynamisk via API (identisk med Opgave 2)
# ==============================================================================
forv_data <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = "*", Tid = "*"),
  lang = "da"
)

nkn1_query <- list(
  TRANSAKT  = "P.31 Husholdningernes forbrugsudgifter",
  PRISENHED = "2020-priser, kædede værdier, (mia. kr.)",
  SÆSON     = "Sæsonkorrigeret",
  Tid       = "*"
)
forbrug_data <- dst_get_data(table = "NKN1", query = nkn1_query)
tail(forbrug_data, 5)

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

# Kvartalsgennemsnit for DI og DST
di_raw <- subset(forv_data, INDIKATOR %in% di_questions)
di_quarterly <- di_raw %>%
  group_by(TID) %>%
  summarise(di_indicator = mean(value, na.rm = TRUE), .groups = "drop")

dst_raw <- subset(forv_data, INDIKATOR == "F1 Forbrugertillidsindikatoren")
dst_quarterly <- dst_raw %>%
  group_by(TID) %>%
  summarise(dst_indicator = mean(value, na.rm = TRUE), .groups = "drop")

# Årlig realvækst i privatforbrug
forbrug_df <- forbrug_data %>%
  arrange(TID) %>%
  mutate(annual_growth = (value / lag(value, 4) - 1) * 100)

forbrug_df <- subset(forbrug_df, !is.na(annual_growth))

# Samler data fra 1. kvartal 2000 og frem (så R2 matcher Opgave 2.1)
model_data <- forbrug_df[, c("TID", "annual_growth")]
model_data <- inner_join(model_data, di_quarterly, by = "TID")
model_data <- inner_join(model_data, dst_quarterly, by = "TID")
model_data <- subset(model_data, TID >= as.Date("2000-01-01"))

# Træner modellerne
model_di  <- lm(annual_growth ~ di_indicator, data = model_data)
model_dst <- lm(annual_growth ~ dst_indicator, data = model_data)

# ==============================================================================
# Opgave 3.1 - Modellens forudsigelser (via koefficienter)
# ==============================================================================
koef_di  <- coef(model_di)
koef_dst <- coef(model_dst)

model_data <- model_data %>%
  mutate(
    est_growth_di  = koef_di["(Intercept)"]  + koef_di["di_indicator"]   * di_indicator,
    est_growth_dst = koef_dst["(Intercept)"] + koef_dst["dst_indicator"] * dst_indicator
  )

# Plot til Opgave 3.1: Faktisk vækst vs. modellernes estimerede værdier over tid
ggplot(model_data, aes(x = TID)) +
  # Diskrete skraverede felter for ekstreme udsving
  annotate("rect", xmin = as.Date("2008-01-01"), xmax = as.Date("2009-12-31"),
           ymin = -Inf, ymax = Inf, alpha = 0.12, fill = "red") +
  annotate("rect", xmin = as.Date("2020-01-01"), xmax = as.Date("2021-06-30"),
           ymin = -Inf, ymax = Inf, alpha = 0.12, fill = "red") +
  
# Tekst til de skraverede felter
  annotate("text", x = as.Date("2009-01-01"), y = 10.5, label = "Finanskrise",
           size = 3.5, color = "grey30", fontface = "italic") +
  annotate("text", x = as.Date("2020-09-15"), y = 10.5, label = "COVID-19",
           size = 3.5, color = "grey30", fontface = "italic") +
  
# Faktisk vækst som blå søjler (samme farve som i Opgave 2)
  geom_col(aes(y = annual_growth, fill = "Faktisk realvækst"), width = 75) +
  
# Modellernes estimerede værdier som linjer
  geom_line(aes(y = est_growth_di, color = "DI's model (Estimeret)"), linewidth = 1) +
  geom_line(aes(y = est_growth_dst, color = "DST's model (Estimeret)"), linewidth = 0.9, linetype = "dashed") +
  
  scale_fill_manual(values = c("Faktisk realvækst" = "#4FA8D8")) +
  scale_color_manual(values = c("DI's model (Estimeret)" = "grey30", "DST's model (Estimeret)" = "#E07B39")) +
  
  scale_y_continuous(
    name = "Årlig realvækst (%)",
    breaks = seq(-10, 12, by = 2)
  ) +
  scale_x_date(
    breaks = seq(as.Date("2000-01-01"), as.Date("2027-01-01"), by = "1 year"),
    limits = as.Date(c("2000-01-01", "2027-01-01")),
    date_labels = "%Y"
  ) +
  labs(
    title = "Modellernes forudsigelser følger den generelle tendens, men misser ekstreme chok som Finanskrisen & Covid-19",
    subtitle = "Faktisk årlig realvækst i privatforbruget vs. estimerede værdier fra DI's og DST's modeller",
    caption = "Kilde: Danmarks Statistik (API: FORV1 og NKN1)",
    x = "År",
    fill = NULL,
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

# ==============================================================================
# Opgave 3.2 - Residualer og residualplot
# ==============================================================================
# Beregner residualer (Faktisk vækst minus Estimeret vækst)
model_data <- model_data %>%
  mutate(
    resid_di  = annual_growth - est_growth_di,
    resid_dst = annual_growth - est_growth_dst
  )

# Samler data til residualplottet med Base R (rbind)
resid_plot_data <- rbind(
  data.frame(
    Model     = "DI's indikator",
    Estimeret = model_data$est_growth_di,
    Residual  = model_data$resid_di
  ),
  data.frame(
    Model     = "DST's indikator",
    Estimeret = model_data$est_growth_dst,
    Residual  = model_data$resid_dst
  )
)

# Optælling af punkter over og under nullinjen
resid_oversigt <- resid_plot_data %>%
  group_by(Model) %>%
  summarise(
    Over_stregen   = sum(Residual > 0, na.rm = TRUE),
    Under_stregen  = sum(Residual < 0, na.rm = TRUE),
    Total          = n(),
    Andel_over_pct = round(Over_stregen / Total * 100, 1),
    .groups = "drop"
  )

head(model_data[, c("resid_di", "resid_dst")])
print(resid_oversigt)

# Plot til Opgave 3.2: Residualer mod forudsagte værdier
ggplot(resid_plot_data, aes(x = Estimeret, y = Residual)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red", linewidth = 0.8) +
  geom_point(color = "#4FA8D8", alpha = 0.75, size = 2.2) +
  facet_wrap(~ Model) +
  labs(
    title = "Både DI & DST har flere residualer under nulpunktslinjen",
    subtitle = "Dette betyder altså at begge indikatorer har været for optimistiske og har overvurderet danskernes faktiske forbrug",
    caption = "Kilde: Danmarks Statistik (API: FORV1 og NKN1)",
    x = "Forudsagt årlig realvækst (%)",
    y = "Residual (procentpoint)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold", size = 11)
  )

# Plot til Opgave 3.2: Residualer over tid - linjediagram
ggplot(model_data, aes(x = TID)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_line(aes(y = annual_growth, color = "Faktisk årlig vækst"), linewidth = 0.9) +
  geom_line(aes(y = resid_di, color = "Residual (DI)"), linewidth = 0.8) +
  geom_line(aes(y = resid_dst, color = "Residual (DST)"), linewidth = 0.8) +
  scale_color_manual(values = c(
    "Faktisk årlig vækst" = "grey25",
    "Residual (DI)"       = "#4FA8D8",
    "Residual (DST)"      = "#E07B39"
  )) +
  scale_x_date(
    breaks = seq(as.Date("2000-01-01"), as.Date("2027-01-01"), by = "1 year"),
    limits = as.Date(c("2000-01-01", "2027-01-01")),
    date_labels = "%Y"
  ) +
  labs(
    title = "Begge modeller rammer skævt ved kriser og har undervurderet forbruget siden 2024",
    subtitle = "Faktisk årlig vækst i husholdningernes forbrug vs. modellernes residualer",
    caption = "Kilde: Danmarks Statistik (API: FORV1 og NKN1)",
    x = "År",
    y = "Procentpoint",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )

#===============================================================================
# Opgave 3.3 - Kun RSS og TSS
#===============================================================================
TSS <- sum((model_data$annual_growth - mean(model_data$annual_growth))^2)

rss_tss_results <- tibble::tibble(
  model = c("DI's indikator", "DST's indikator"),
  RSS   = round(c(sum(model_data$resid_di^2), sum(model_data$resid_dst^2)), 1),
  TSS   = round(TSS, 1)
)
rss_tss_results

#===============================================================================
# Opgave 3.4 - Tilføjer forklaringsgraden (R2) via ligningen 1 - RSS/TSS
#===============================================================================
rss_tss_results$R2 <- round(1 - (rss_tss_results$RSS / rss_tss_results$TSS), 3)
rss_tss_results