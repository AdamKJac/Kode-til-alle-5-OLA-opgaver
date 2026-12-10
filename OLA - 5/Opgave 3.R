#===============================================================================
# Forberedelse
#===============================================================================
# Indlæs de nødvendige pakker
library(dplyr)
library(tidyr)
library(ggplot2)
library(ordinal) # Pakken der indeholder clm()

# Indlæser data med base R (read.csv2 håndterer automatisk ; og ,)
raa_data <- read.csv2(
  "regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv",
  fileEncoding = "latin1",
  check.names = FALSE
)

# Udvælger og omdøber de nødvendige kolonner (inkl. 2016-2019 til DI-figurer i 3.3)
df <- select(
  raa_data,
  svar = `Hvordan ser du mulighederne for at låne penge til din virksomhed? (fiktivt spørgsmål)`,
  ansatte = `Antal ansatte Cvr-nr.`,
  branchekode = `Branchekode primær`,
  etableringsdato = `Etableringsdato`,
  balance_2016 = `Balance 2016 (1.000 kr)`,
  balance_2017 = `Balance 2017 (1.000 kr)`,
  balance_2018 = `Balance 2018 (1.000 kr)`,
  balance_2019 = `Balance 2019 (1.000 kr)`,
  balance_2020 = `Balance 2020 (1.000 kr)`,
  soliditet_2016 = `Soliditetsgrad 2016 (%)`,
  soliditet_2017 = `Soliditetsgrad 2017 (%)`,
  soliditet_2018 = `Soliditetsgrad 2018 (%)`,
  soliditet_2019 = `Soliditetsgrad 2019 (%)`,
  soliditet_2020 = `Soliditetsgrad 2020 (%)`,
  kort_gaeld_2020 = `Kortfristet gæld 2020 (1.000 kr)`,
  afkast_2020 = `Afkastningsgrad 2020 (%)`,
  likviditet_2020 = `Likviditetsgrad 2020 (%)`,
  ek_forrentning_2020 = `Egenkapital forrentning 2020 (%)`
)

# Fjerner evt. mellemrum og retter tastefejlen "Dårlig" til "Dårlige"
df$svar <- trimws(df$svar)
df$svar <- ifelse(df$svar == "Dårlig", "Dårlige", df$svar)

# Beregner virksomhedens alder i 2020
dato <- as.Date(df$etableringsdato, format = "%d-%m-%Y")
df$etableringsaar <- as.numeric(format(dato, "%Y"))
df$alder_2020 <- 2020 - df$etableringsaar

# Beregner kortsigtet gældsgrad i procent af balancen
df$kortsigtet_gaeldsgrad_2020 <- (df$kort_gaeld_2020 / df$balance_2020) * 100

# Opdeler i 4 hovedbrancher ud fra de to første cifre i branchekoden (DB07)
kode2 <- df$branchekode %/% 10000
df$branche_gruppe <- ifelse(
  kode2 >= 10 & kode2 <= 33, "Industri",
  ifelse(
    kode2 >= 41 & kode2 <= 43, "Byggeri",
    ifelse(kode2 >= 49 & kode2 <= 53, "Transport", "Andet")
  )
)
df$branche_gruppe <- factor(
  df$branche_gruppe,
  levels = c("Industri", "Byggeri", "Transport", "Andet")
)

# Tjek branchefordelingen
table(df$branche_gruppe)

# Farvepalette der bruges på tværs af figurerne (rød -> grå -> blå)
farver_5 <- c("#b2182b", "#ef8a62", "#bdbdbd", "#67a9cf", "#2166ac")

#===============================================================================
# Opgave 3.1 - Illustration af spørgsmålet (med "Ved ikke")
#===============================================================================
kategorier_6 <- c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode", "Ved ikke")
svar_faktor_6 <- factor(df$svar, levels = kategorier_6)

svar_tabel_6 <- table(svar_faktor_6)
svar_pct_6 <- prop.table(svar_tabel_6) * 100

# Tjek tallene i konsollen
round(svar_pct_6, 1)

par(mar = c(6, 4, 5, 2))

bp_6 <- barplot(
  svar_pct_6,
  main = "Over 7 ud af 10 virksomheder ser gode muligheder for at låne penge",
  ylab = "Andel af virksomheder (%)",
  col = c(farver_5, "grey85"),
  ylim = c(0, max(svar_pct_6) * 1.25),
  las = 1
)

mtext(
  paste0("Hvordan ser du mulighederne for at låne penge til din virksomhed? (N = ", sum(svar_tabel_6), ")"),
  side = 3,
  line = 0.5,
  cex = 0.85
)

text(
  x = bp_6,
  y = svar_pct_6,
  labels = paste0(round(svar_pct_6, 1), "%\n(n=", svar_tabel_6, ")"),
  pos = 3,
  cex = 0.8
)

mtext(
  "Kilde: Udleveret regnskabs- og spørgeskemadata (OLA 5) samt egne beregninger.",
  side = 1,
  line = 4.2,
  adj = 1,
  cex = 0.75,
  font = 3
)

#===============================================================================
# Opgave 3.1 - Illustration af spørgsmålet (uden "Ved ikke")
#===============================================================================
df_31 <- filter(df, svar != "Ved ikke")
kategorier_5 <- c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode")
svar_faktor_5 <- factor(df_31$svar, levels = kategorier_5)

svar_tabel_5 <- table(svar_faktor_5)
svar_pct_5 <- prop.table(svar_tabel_5) * 100
antal_ved_ikke <- sum(df$svar == "Ved ikke", na.rm = TRUE)

# Tjek tallene i konsollen
round(svar_pct_5, 1)

par(mar = c(6, 4, 5, 2))

bp_5 <- barplot(
  svar_pct_5,
  main = "72 % af virksomhederne ser positivt på deres lånemuligheder",
  ylab = "Andel af virksomheder (%)",
  col = farver_5,
  ylim = c(0, max(svar_pct_5) * 1.25),
  las = 1
)

mtext(
  paste0("N = ", sum(svar_tabel_5), " virksomheder (", antal_ved_ikke, " 'Ved ikke' udeladt)"),
  side = 3,
  line = 0.5,
  cex = 0.85
)

text(
  x = bp_5,
  y = svar_pct_5,
  labels = paste0(round(svar_pct_5, 1), "%\n(n=", svar_tabel_5, ")"),
  pos = 3,
  cex = 0.8
)

mtext(
  "Kilde: Udleveret regnskabs- og spørgeskemadata (OLA 5) samt egne beregninger.",
  side = 1,
  line = 4.2,
  adj = 1,
  cex = 0.75,
  font = 3
)

#===============================================================================
# Opgave 3.2 - Cumulative Link Models (fra generel til specifik model)
#===============================================================================
# Fjerner "Ved ikke" samt rækker <= 0 på variable der skal log-transformeres
df_model <- filter(
  df,
  svar != "Ved ikke",
  balance_2020 > 0,
  ansatte > 0,
  likviditet_2020 > 0
)

# Gør responsvariablen til en ordnet faktor (krav for clm())
df_model$svar <- factor(
  df_model$svar,
  levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode"),
  ordered = TRUE
)

# Log-transformerer de skæve variable
df_model$log_balance <- log(df_model$balance_2020)
df_model$log_ansatte <- log(df_model$ansatte)
df_model$log_likviditet_2020 <- log(df_model$likviditet_2020)

# Udvælger alle modelvariable og fjerner NA, så alle 4 modeller har præcis samme n
df_model <- select(
  df_model,
  svar, log_balance, afkast_2020, soliditet_2020, log_ansatte, alder_2020,
  kortsigtet_gaeldsgrad_2020, log_likviditet_2020, ek_forrentning_2020,
  branche_gruppe
)
df_model <- na.omit(df_model)

nrow(df_model) # Tjek antal virksomheder i modellerne

# --- Model 1 (fm1): Fuld model med DI's Tabel 1-variable (alder i stedet for årstal) ---
fm1 <- clm(
  svar ~ log_balance + afkast_2020 + soliditet_2020 + log_ansatte + alder_2020,
  data = df_model,
  link = "logit"
)

summary(fm1)
drop1(fm1, test = "Chisq") # Tester hvilke variable der bidrager signifikant

# --- Model 2 (fm2): Reduceret model (kun de signifikante variable fra fm1) ---
fm2 <- clm(
  svar ~ log_balance + log_ansatte,
  data = df_model,
  link = "logit"
)

summary(fm2)
anova(fm2, fm1) # Stor p-værdi = OK at fjerne afkast, soliditet og alder

# --- Model 3 (fm3): Udvidet model (fm2 + vores egne ekstra variable) ---
fm3 <- clm(
  svar ~ log_balance + log_ansatte + kortsigtet_gaeldsgrad_2020 +
    log_likviditet_2020 + ek_forrentning_2020 + branche_gruppe,
  data = df_model,
  link = "logit"
)

summary(fm3)
drop1(fm3, test = "Chisq") # Tester hvilke af de nye variable der bidrager
anova(fm2, fm3)            # Bidrager de fire nye variable samlet set?

# --- Model 4 (fm4): Endelig model (kun de signifikante variable fra fm3) ---
fm4 <- clm(
  svar ~ log_balance + log_ansatte + kortsigtet_gaeldsgrad_2020 + log_likviditet_2020,
  data = df_model,
  link = "logit"
)

summary(fm4)
anova(fm2, fm4) # Er den endelige model bedre end fm2? (lille p = ja)
anova(fm4, fm3) # Er den lige så god som fm3? (stor p = ja)

# Sammenligning af alle 4 modeller (lavest AIC = bedst)
AIC(fm1, fm2, fm3, fm4)

# Test af antagelsen om proportional odds (stor p-værdi = ingen brud)
nominal_test(fm2)
nominal_test(fm4)

# Odds Ratios med 95 % konfidensintervaller for fm2
or_ci_fm2 <- exp(confint(fm2))
or_tabel_fm2 <- cbind(
  Odds_Ratio = exp(coef(fm2)[rownames(or_ci_fm2)]),
  or_ci_fm2
)
round(or_tabel_fm2, 4)

# Odds Ratios med 95 % konfidensintervaller for fm4 (endelig model)
or_ci_fm4 <- exp(confint(fm4))
or_tabel_fm4 <- cbind(
  Odds_Ratio = exp(coef(fm4)[rownames(or_ci_fm4)]),
  or_ci_fm4
)
round(or_tabel_fm4, 4)

# Forudsagte sandsynligheder for en typisk virksomhed (median på øvrige variable)
# med lille (3 mio.), mellem (12 mio.) og stor (50 mio.) balance
eksempel_data <- data.frame(
  log_balance = log(c(3000, 12000, 50000)),
  log_ansatte = median(df_model$log_ansatte),
  kortsigtet_gaeldsgrad_2020 = median(df_model$kortsigtet_gaeldsgrad_2020),
  log_likviditet_2020 = median(df_model$log_likviditet_2020)
)

forudsagt <- predict(fm4, newdata = eksempel_data, type = "prob")$fit
rownames(forudsagt) <- c("Balance 3 mio.", "Balance 12 mio.", "Balance 50 mio.")
round(forudsagt * 100, 1)

#===============================================================================
# kontroltjek: Lander automatisk AIC-selektion på den samme model som fm4?
# ==============================================================================
fm_fuld <- clm(
  svar ~ log_balance + afkast_2020 + soliditet_2020 + log_ansatte + alder_2020 +
    kortsigtet_gaeldsgrad_2020 + log_likviditet_2020 + ek_forrentning_2020 + branche_gruppe,
  data = df_model, link = "logit"
)
step(fm_fuld, direction = "backward", trace = 0)

# ==============================================================================
# Visuelt udvikling i AIC fra fm1 til fm4
# ==============================================================================
aic_df <- AIC(fm1, fm2, fm3, fm4)
aic_df$Model <- factor(
  c("fm1\n(DI fuld)", "fm2\n(DI reduceret)", "fm3\n(Udvidet)", "fm4\n(Endelig)"),
  levels = c("fm1\n(DI fuld)", "fm2\n(DI reduceret)", "fm3\n(Udvidet)", "fm4\n(Endelig)")
)
aic_df$Bedst <- ifelse(aic_df$AIC == min(aic_df$AIC), "Bedste model", "Øvrige modeller")

graf_aic <- ggplot(aic_df, aes(x = Model, y = AIC, group = 1)) +
  geom_line(color = "grey65", linewidth = 1) +
  geom_point(aes(color = Bedst), size = 5) +
  geom_text(
    aes(label = paste0(round(AIC, 1), "\n(df = ", df, ")")),
    vjust = -0.8, size = 3.5, fontface = "bold", color = "grey20"
  ) +
  scale_color_manual(values = c("Bedste model" = "#2166ac", "Øvrige modeller" = "#999999")) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.35))) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12.5),
    plot.subtitle = element_text(size = 9.5, color = "#4d4d4d"),
    plot.caption = element_text(hjust = 1, face = "italic", color = "darkgray"),
    legend.position = "none",
    panel.grid.minor = element_blank()
  ) +
  labs(
    title = "Den endelige model (fm4) giver den laveste AIC og bedste balance",
    subtitle = "Udvikling i AIC på tværs af de fire modeller (lavere AIC = bedre fit justeret for antal parametre)",
    x = NULL,
    y = "AIC-værdi",
    caption = "Kilde: Udleveret regnskabs- og spørgeskemadata (OLA 5) samt egne beregninger"
  )

print(graf_aic)

# ==============================================================================
# Koefficientplot (Odds Ratios med 95 % konfidensintervaller) for fm4
# ==============================================================================
or_df <- as.data.frame(or_tabel_fm4)
colnames(or_df) <- c("OR", "Lav", "Høj")
or_df$Variabel <- c(
  "Log(Balance)",
  "Log(Antal ansatte)",
  "Kortsigtet gældsgrad (%)",
  "Log(Likviditetsgrad)"
)
or_df$Retning <- ifelse(or_df$OR > 1, "Positiv effekt (OR > 1)", "Negativ effekt (OR < 1)")

graf_or <- ggplot(or_df, aes(x = OR, y = reorder(Variabel, OR), color = Retning)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey40", linewidth = 0.8) +
  geom_errorbar(aes(xmin = Lav, xmax = Høj), width = 0.2, linewidth = 1, orientation = "y") +
  geom_point(size = 4) +
  geom_text(
    aes(label = paste0("OR = ", round(OR, 2))),
    vjust = -1.1, size = 3.4, fontface = "bold", show.legend = FALSE
  ) +
  scale_color_manual(
    values = c("Positiv effekt (OR > 1)" = "#2166ac", "Negativ effekt (OR < 1)" = "#b2182b")
  ) +
  scale_x_continuous(expand = expansion(mult = c(0.1, 0.15))) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12.5),
    plot.subtitle = element_text(size = 9.5, color = "#4d4d4d"),
    plot.caption = element_text(hjust = 1, face = "italic", color = "darkgray"),
    legend.position = "bottom",
    legend.title = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  labs(
    title = "Virksomhedens balance er den klart stærkeste drivkraft for gode lånemuligheder",
    subtitle = "Odds Ratios med 95 % konfidensintervaller fra fm4 (stiplet linje ved 1 = ingen effekt)",
    x = "Odds Ratio (OR)",
    y = NULL,
    caption = "Kilde: Udleveret regnskabs- og spørgeskemadata (OLA 5) samt egne beregninger"
  )

print(graf_or)

# ==============================================================================
# Forudsagte sandsynligheder fra fm4 (effekten af virksomhedens balance)
# ==============================================================================
bal_seq <- seq(
  quantile(df_model$log_balance, 0.05),
  quantile(df_model$log_balance, 0.95),
  length.out = 100
)

ny_data <- data.frame(
  log_balance = bal_seq,
  log_ansatte = median(df_model$log_ansatte),
  kortsigtet_gaeldsgrad_2020 = median(df_model$kortsigtet_gaeldsgrad_2020),
  log_likviditet_2020 = median(df_model$log_likviditet_2020)
)

pred_probs <- as.data.frame(predict(fm4, newdata = ny_data, type = "prob")$fit)
pred_probs$Balance_mio <- exp(ny_data$log_balance) / 1000

pred_long <- pivot_longer(
  pred_probs,
  cols = -Balance_mio,
  names_to = "Svar",
  values_to = "Sandsynlighed"
)
pred_long$Svar <- factor(
  pred_long$Svar,
  levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode")
)

graf_pred <- ggplot(pred_long, aes(x = Balance_mio, y = Sandsynlighed * 100, color = Svar)) +
  geom_line(linewidth = 1.2) +
  scale_x_log10(
    breaks = c(2, 5, 10, 25, 50, 100, 250),
    labels = function(x) paste0(x, " mio.")
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    labels = function(x) paste0(x, " %")
  ) +
  scale_color_manual(values = farver_5, name = "Vurdering:") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12.5),
    plot.subtitle = element_text(size = 9.5, color = "#4d4d4d"),
    plot.caption = element_text(hjust = 1, face = "italic", color = "darkgray"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  ) +
  labs(
    title = "Jo større balance, desto højere sandsynlighed for 'Meget gode' lånemuligheder",
    subtitle = "Forudsagte sandsynligheder fra fm4 (øvrige variable holdt på medianen, logaritmisk x-akse)",
    x = "Balance i 2020 (mio. kr.)",
    y = "Forudsagt sandsynlighed",
    caption = "Kilde: Udleveret regnskabs- og spørgeskemadata (OLA 5) samt egne beregninger"
  )

print(graf_pred)

#===============================================================================
# Opgave 3.3 (Graf 1) - 100 %-søjlediagram: Balance-kvartiler vs. svarfordeling
#===============================================================================
# Regner log_balance tilbage til 1.000 kr og deler op i 4 lige store grupper (kvartiler)
df_model$balance_kr <- exp(df_model$log_balance)
graenser <- quantile(df_model$balance_kr, probs = c(0, 0.25, 0.50, 0.75, 1))

# Tjek de præcise kvartil-grænser i mio. kr. i konsollen
round(graenser / 1000, 1)

df_model$balance_gruppe <- cut(
  df_model$balance_kr,
  breaks = graenser,
  include.lowest = TRUE,
  labels = c(
    "Mindste 25%\n(< 5,5 mio.)",
    "25-50%\n(5,5-13 mio.)",
    "50-75%\n(13-37 mio.)",
    "Største 25%\n(> 37 mio.)"
  )
)

# Beregner procentfordeling inden for hver balance-gruppe
bal_tabel <- table(df_model$balance_gruppe, df_model$svar)
bal_pct <- prop.table(bal_tabel, margin = 1) * 100
round(bal_pct, 1)

# Vandret 100 %-stablet søjlediagram
par(mar = c(8, 8.5, 4, 1.5), xpd = TRUE)

bp_kvartil <- barplot(
  t(bal_pct),
  horiz = TRUE,
  col = farver_5,
  las = 1,
  border = "white",
  xlab = "Andel af virksomheder (%)",
  main = "Større virksomheder vurderer deres lånemuligheder markant bedre (2020)",
  cex.main = 0.95,
  cex.names = 0.8
)

# Skriver procenterne inde i felterne (kun hvis feltet er mindst 5 %)
for (i in 1:nrow(bal_pct)) {
  kumuleret <- cumsum(bal_pct[i, ])
  midtpunkter <- kumuleret - (bal_pct[i, ] / 2)
  for (j in 1:ncol(bal_pct)) {
    if (bal_pct[i, j] >= 5) {
      text(
        x = midtpunkter[j],
        y = bp_kvartil[i],
        labels = paste0(round(bal_pct[i, j]), "%"),
        cex = 0.75
      )
    }
  }
}

legend(
  "bottom",
  inset = c(0, -0.42),
  legend = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode"),
  fill = farver_5,
  ncol = 3,
  bty = "n",
  cex = 0.8
)

par(xpd = FALSE)

mtext(
  "Kilde: Udleveret regnskabs- og spørgeskemadata (OLA 5) samt egne beregninger.",
  side = 1,
  line = 6.5,
  adj = 1,
  cex = 0.75,
  font = 3
)

#===============================================================================
# Opgave 3.3 (Graf 2 & 3) - DI-stil over 5 år (2016-2020)
#===============================================================================
# Opretter de 3 hovedgrupper (Positiv / Neutral / Negativ) uden "Ved ikke"
df_di <- filter(df, svar != "Ved ikke")

df_di$svar_gruppe <- ifelse(
  df_di$svar %in% c("Gode", "Meget gode"), "Positiv",
  ifelse(df_di$svar == "Neutrale", "Neutral", "Negativ")
)
df_di$svar_gruppe <- factor(
  df_di$svar_gruppe,
  levels = c("Positiv", "Neutral", "Negativ")
)

aar <- 2016:2020
grupper <- c("Positiv", "Neutral", "Negativ")
farver_di <- c("#2166ac", "#bdbdbd", "#b2182b")

# --- DI-figur A: Soliditetsgrad 2016-2020 (som side 6 i DI-artiklen) ---
gns_soliditet <- matrix(NA, nrow = 3, ncol = 5, dimnames = list(grupper, aar))

for (i in 1:length(aar)) {
  kol_navn <- paste0("soliditet_", aar[i])
  gns_soliditet[, i] <- tapply(df_di[[kol_navn]], df_di$svar_gruppe, mean, na.rm = TRUE)[grupper]
}

round(gns_soliditet, 2) # Se tallene i konsollen

par(mar = c(5.5, 4, 4.5, 1.5))

barplot(
  gns_soliditet,
  beside = TRUE,
  col = farver_di,
  ylim = c(0, max(gns_soliditet) * 1.25),
  ylab = "Gns. soliditetsgrad (%)",
  main = "Soliditetsgrad fordelt på vurdering af lånemuligheder (2016-2020)",
  las = 1,
  cex.main = 0.95
)

legend(
  "top",
  legend = c("Positiv (gode/meget gode)", "Neutral", "Negativ (dårlige/meget dårlige)"),
  fill = farver_di,
  horiz = TRUE,
  bty = "n",
  cex = 0.75
)

mtext(
  "Kilde: Udleveret regnskabs- og spørgeskemadata (OLA 5) samt egne beregninger.",
  side = 1,
  line = 4,
  adj = 1,
  cex = 0.75,
  font = 3
)

# --- DI-figur B: Log(Balance) 2016-2020 (som side 4 i DI-artiklen) ---
gns_log_bal <- matrix(NA, nrow = 3, ncol = 5, dimnames = list(grupper, aar))

for (i in 1:length(aar)) {
  kol_navn <- paste0("balance_", aar[i])
  bal_aar <- df_di[[kol_navn]]
  log_bal_aar <- ifelse(bal_aar > 0, log(bal_aar), NA)
  gns_log_bal[, i] <- tapply(log_bal_aar, df_di$svar_gruppe, mean, na.rm = TRUE)[grupper]
}

round(gns_log_bal, 2) # Se tallene i konsollen

par(mar = c(5.5, 4, 4.5, 1.5))

barplot(
  gns_log_bal,
  beside = TRUE,
  col = farver_di,
  ylim = c(0, max(gns_log_bal) * 1.25),
  ylab = "Gns. log(Balance)",
  main = "Størrelse (log balance) fordelt på vurdering af lånemuligheder (2016-2020)",
  las = 1,
  cex.main = 0.95
)

legend(
  "top",
  legend = c("Positiv (gode/meget gode)", "Neutral", "Negativ (dårlige/meget dårlige)"),
  fill = farver_di,
  horiz = TRUE,
  bty = "n",
  cex = 0.75
)

mtext(
  "Kilde: Udleveret regnskabs- og spørgeskemadata (OLA 5) samt egne beregninger.",
  side = 1,
  line = 4,
  adj = 1,
  cex = 0.75,
  font = 3
)
