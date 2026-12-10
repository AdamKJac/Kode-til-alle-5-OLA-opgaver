# ==========================================
# Indlæsning af nødvendige pakker
# ==========================================
library(restatapi)
library(eurostat)
library(dplyr)
library(ggplot2)
library(tidyr)

# ==============================================================================
# Opgave 5.1 - Hent data og Sammenlign alle lande
# ==============================================================================

allTabs <- get_eurostat_toc()

#Hent metadata
df_euro_data=get_eurostat_dsd("namq_10_fcs")

#Undersøg metadata mhp filtrering
unique(df_euro_data$concept)

#Undersøg hver variabel for vædier
df_euro_data |> filter(concept=="freq")
df_euro_data |> filter(concept=="unit")
df_euro_data |> filter(concept=="s_adj")
df_euro_data |> filter(concept=="na_item")
df_euro_data |> filter(concept=="geo")

# Henter metadata og data fra det NYE datasæt (namq_10_fcs)
landekoder <- c("DK", "BE", "NL", "SE", "AT", "DE", "FR", "IT", "ES")
myeuquery <- list(
  na_item = "P31_S14",   # Husholdningernes forbrug
  unit = "CLV_PCH_SM",   # Kvartalsvis årlig realvækst (%)
  s_adj = "SCA",         # Sæsonkorrigeret
  time = ">2000-01-01",
  geo = landekoder
) 

# Henter data via restatapi (sætter datoformat for nemmere filtrering)
df_euro <- get_eurostat_data("namq_10_fcs", filters = myeuquery)

# Sorter dataene kronologisk pr. land (vigtigt for at lag() udregningen rammer rigtigt)
df_euro <- df_euro[order(df_euro$geo, df_euro$time), ]

# Laver en ny kolonne med rigtige datoer (uden at ødelægge din gamle time-kolonne)
tid_tekst <- as.character(df_euro$time)
tid_tekst <- gsub("-Q1", "-01-01", tid_tekst)
tid_tekst <- gsub("-Q2", "-04-01", tid_tekst)
tid_tekst <- gsub("-Q3", "-07-01", tid_tekst)
tid_tekst <- gsub("-Q4", "-10-01", tid_tekst)
df_euro$dato <- as.Date(tid_tekst)

# Definerer den specifikke COVID-19 periode (Feedback: 2020Q1 til 2022Q2)
covid_start <- as.Date("2020-01-01")
covid_end   <- as.Date("2022-06-30")

# Bygger Facet-graf for at sammenligne ALLE lande
ggplot(df_euro, aes(x = dato, y = values)) +
  annotate("rect", xmin = covid_start, xmax = covid_end, ymin = -Inf, ymax = Inf, alpha = 0.2, fill = "red") +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed") +
  geom_line(color = "steelblue", linewidth = 0.8) +
  facet_wrap(~ geo, ncol = 3) +
  labs(
    title = "Spanien blev hårdest ramt af Covid-19, imens de skandinaviske lande slap mildest",
    subtitle = "Kvartalsvis årlig realvækst for husholdningernes forbrug",
    x = "År", y = "Realvækst (%)",
    caption = "Kilde: Eurostat (namq_10_fcs)"
  ) +
  theme_minimal() +
  theme(strip.text = element_text(face = "bold", size = 10))


# ==============================================================================
# Opgave 5.2 - Højeste gennemsnitlige realvækst (2000 - nu)
# ==============================================================================
# Udregner gennemsnit per land
gns_total <- aggregate(values ~ geo, data = df_euro, FUN = mean, na.rm = TRUE)

# Sorterer datasættet faldende for at finde topscoreren
gns_total <- gns_total[order(-gns_total$values), ]

print("Landet med den højeste gennemsnitlige realvækst (2000 - nu):")
print(head(gns_total, 1))

ggplot(gns_total, aes(x = reorder(geo, -values), y = values)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = paste0(round(values, 2), " %")),
    vjust = -0.5,
    size = 4,
    fontface = "bold"
  ) +
  labs(
    title = "Sverige (SE) har haft den højeste gennemsnitlige kvartalsvise årlige realvækst",
    subtitle = "Gennemsnitlig realvækst pr. land (fra år 2000 og frem)",
    x = "Land",
    y = "Gns. kvartalsvis årlig realvækst (%)",
    caption = "Kilde: Eurostat (namq_10_fcs)"
  ) +
  theme_minimal() +
  theme(plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)))


# ==============================================================================
# Opgave 5.3 - Coronakrisen som outlier (ekskl. 2020Q1 - 2022Q2)
# ==============================================================================
# Fjerner Coronaperioden ved hjælp af den nye 'dato'-kolonne
df_euro_uden_corona <- subset(df_euro, dato < covid_start | dato > covid_end)

# Udregner det nye gennemsnit uden Corona
gns_uden_corona <- aggregate(values ~ geo, data = df_euro_uden_corona, FUN = mean, na.rm = TRUE)

# Sammenligner effekten ved at merge de to gennemsnit
sammenligning <- merge(gns_total, gns_uden_corona, by = "geo", suffixes = c("_Total", "_UdenCorona"))

# Udregner differencen (tabet forårsaget af Corona i procentpoint)
sammenligning$Effekt <- sammenligning$values_Total - sammenligning$values_UdenCorona

# Sorterer stigende (mest negative tal først) for at finde den største nedtur
sammenligning <- sammenligning[order(sammenligning$Effekt), ]

print("Landet hvor Corona-outlieren havde størst negativ påvirkning (største procentpoint fald):")
print(head(sammenligning, 1))

# Gør data langt, så ggplot kan lave grupperede søjler
plot_data_grupperet <- tidyr::pivot_longer(
  sammenligning,
  cols = c(values_Total, values_UdenCorona),
  names_to = "Periode",
  values_to = "Vaerdi"
)

# Omdøber teksten til grafens farveforklaring
plot_data_grupperet$Periode <- ifelse(
  plot_data_grupperet$Periode == "values_Total",
  "Total (inkl. Corona)",
  "Uden Corona (ekskl. 2020Q1-2022Q2)"
)

ggplot(plot_data_grupperet, aes(x = reorder(geo, Effekt), y = Vaerdi, fill = Periode)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(
    data = sammenligning,
    aes(
      x = reorder(geo, Effekt),
      y = pmax(values_Total, values_UdenCorona),
      label = paste0(round(Effekt, 2), " pp")
    ),
    inherit.aes = FALSE,
    vjust = -0.8,
    size = 3.5,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "Total (inkl. Corona)" = "indianred",
      "Uden Corona (ekskl. 2020Q1-2022Q2)" = "steelblue"
    )
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Spanien er blevet påvirket mest negativt af Corona-krisen",
    subtitle = "Landene er sorteret fra venstre mod højre efter, hvor stort det økonomiske tab var",
    x = "Land",
    y = "Gennemsnitlig Realvækst (%)",
    caption = "Kilde: Eurostat (namq_10_fcs)",
    fill = "Datakilde:"
  ) +
  theme_minimal() +
  theme(
    plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray"),
    legend.position = "top"
  )

# ==============================================================================
# Opgave 5.4 - Gennemsnitlig realvækst fra 1. kvartal 2020 og frem til nu
# ==============================================================================
# Isolerer hele perioden fra 1. kvartal 2020 og frem til nu via 'dato'-kolonnen
df_2020_og_frem <- subset(df_euro, dato >= as.Date("2020-01-01"))

# Udregner gennemsnit per land
gns_2020_og_frem <- aggregate(values ~ geo, data = df_2020_og_frem, FUN = mean, na.rm = TRUE)

# Sorterer stigende (laveste vækst / hårdeste fald først)
gns_2020_og_frem <- gns_2020_og_frem[order(gns_2020_og_frem$values), ]

print("Landet med den laveste gennemsnitlige realvækst (2020Q1 - nu):")
print(head(gns_2020_og_frem, 1))

# Tilføjer kolonne til at farveopdele negativ (rød) og positiv (blå) vækst
gns_2020_og_frem$Positiv_vaekst <- gns_2020_og_frem$values >= 0

ggplot(gns_2020_og_frem, aes(x = reorder(geo, values), y = values, fill = Positiv_vaekst)) +
  geom_col() +
  scale_fill_manual(values = c("FALSE" = "indianred", "TRUE" = "steelblue"), guide = "none") +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.8) +
  geom_text(
    aes(
      label = paste0(round(values, 2), " %"),
      vjust = ifelse(values >= 0, -0.5, 1.5)
    ),
    size = 4,
    fontface = "bold"
  ) +
  labs(
    title = "Østrig (AT) har haft den svageste gennemsnitlige realvækst fra 2020 og frem",
    subtitle = "Gennemsnitlig kvartalsvis årlig realvækst fra 2020Q1 til nu (sorteret fra lavest til højest)",
    x = "Land",
    y = "Gns. Realvækst (%)",
    caption = "Kilde: Eurostat (namq_10_fcs)"
  ) +
  theme_minimal() +
  theme(plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray")) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15)))
