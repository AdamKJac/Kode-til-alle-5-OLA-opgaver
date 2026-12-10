library(dkstat)
library(dplyr)
library(stringr)
library(ggplot2)
library(scales)

# ==============================================================================
# Opgave 1.1 - Det første skridt
# ==============================================================================
# Henter metadata for at se variabler
meta_postnr1 <- dst_meta("POSTNR1")

meta_postnr1$variables
meta_postnr1$values$PNR20

# Definerer query til POSTNR1
my_query <- list(
  PNR20 = "*",
  Tid = "2026"
)

# Henter data
dst_data <- dst_get_data(table = "POSTNR1", query = my_query)

# ==============================================================================
# Opgave 1.2 - Kategori-variabel
# ==============================================================================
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

# Konverterer bycat til factor og låser rækkefølgen til plots senere
dst_data$bycat <- factor(
  dst_data$bycat, 
  levels = c("landsby", "lille by", "almindelig by", "større by", "storby")
)

# ==============================================================================
# Opgave 1.3 - Merge de to dataframes
# ==============================================================================
# Indlæser filen med boliger
bolig_df <- read.csv2("Bolig_siden.csv", fileEncoding = "UTF-8") 

# Sikrer at postnr i bolig_df læses som tekst (character) for at matche med DST
bolig_df <- bolig_df %>%
  mutate(postnr = as.character(postnr))

# samler og fletter datasættende på postnummer
merged_df <- merge(bolig_df, dst_data, by = "postnr", all.x = TRUE)

# Trækker alle de rækker ud, hvor indbyggertallet IKKE kom med over fra DST-data
na_rækker <- merged_df %>% 
  filter(is.na(indbyggertal))

# Skaber et overblik over hvor mange NA-værdier det drejer sig om
na_overblik <- na_rækker %>%
  count(postnr) %>%
  arrange(desc(n)) # Sorterer, så postnummeret med flest mangler ligger øverst

# Printer listen med manglende postnumre
print(na_overblik)

# Beholder alle rækker, hvor bycat IKKE er NA eller "Uoplyst"
merged_df_renset <- merged_df %>%
  filter(!is.na(bycat) & bycat != "Uoplyst")

# Viser overblik over fordelingen
table(merged_df_renset$bycat)

# ==============================================================================
# Opgave 1.4 - Plot
# ==============================================================================
plot_data <- merged_df_renset

# Graf 1: Antal boliger pr. bytype
ggplot(plot_data, aes(x = bycat, fill = bycat)) +
  geom_bar() +
  geom_text(
    stat = "count", 
    aes(
      label = label_percent(accuracy = 0.1)(after_stat(prop)), 
      group = 1
    ),
    vjust = -0.5,     
    fontface = "bold" 
  ) +
  labs(title = "Der flest boliger til salg i bytyperne almindelig & større by", 
       x = "Bytype", 
       y = "Antal boliger", 
       caption = "Kilde: Danmarks Statistik (POSTNR1). Bolig_siden webscraping.") +
  theme_minimal() + 
  theme(plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray"))

# Rensning af kvadratmeterpris for at fjerne punktummer før gennemsnittet beregnes
plot_data <- plot_data %>%
  mutate(
    kvmpris = as.numeric(str_remove_all(kvmpris, "\\."))
  )

# Graf 2: Kvadratmeterpris pr. bytype
ggplot(plot_data, aes(x = bycat, y = kvmpris, fill = bycat)) +
  geom_bar(stat = "summary", fun = "mean") +
  scale_y_continuous(
    labels = label_number(big.mark = ".", decimal.mark = ",", suffix = " kr.")
  ) +
  labs(
    title = "Den gennemsnitlige kvm2 er højest i kategorien større by", 
    x = "Bytype", 
    y = "Gns. Kvadratmeterpris",
    caption = "Kilde: Danmarks Statistik (POSTNR1). Bolig_siden webscraping.",
    fill = "Bytype"
  ) +
  theme_minimal() + 
  theme(plot.caption = element_text(hjust = 0, face = "italic", color = "darkgray"))

# ==============================================================================
# Bevis på vores outlier påstand i Landsby
# ==============================================================================
# Konvertér kvmpris til tal først (så både tabel og boxplot virker)
merged_df_renset <- merged_df_renset %>%
  mutate(kvmpris = as.numeric(gsub("[^0-9]", "", kvmpris))) %>%
  mutate(kvmpris = as.numeric(kvmpris))

# Tabel med Gennemsnit vs. median pr. bykategori
bycat_oversigt <- merged_df_renset %>%
  group_by(bycat) %>%
  summarise(
    Antal = n(),
    Gns_kvmpris = round(mean(kvmpris, na.rm = TRUE), 0),
    Median_kvmpris = round(median(kvmpris, na.rm = TRUE), 0),
    Maks_kvmpris = round(max(kvmpris, na.rm = TRUE), 0)
  )

print(bycat_oversigt)

# Boxplot
graf_bycat_box <- ggplot(merged_df_renset, aes(x = bycat, y = kvmpris, fill = bycat)) +
  geom_boxplot(alpha = 0.8, show.legend = FALSE) +
  coord_cartesian(ylim = c(0, 75000)) +
  scale_y_continuous(labels = function(x) paste0(format(x, big.mark = "."), " kr.")) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    plot.subtitle = element_text(size = 9.5, color = "#4d4d4d"),
    plot.caption = element_text(hjust = 1, face = "italic", color = "darkgray")
  ) +
  labs(
    title = "Medianprisen i landsby ligger lavere få dyre boliger trækker altså snittet op",
    subtitle = "Fordeling af kvadratmeterpriser på tværs af de fem bykategorier (zoomet til 0–75.000 kr.)",
    x = "Bytype",
    y = "Kvadratmeterpris (kr.)",
    caption = "Kilde: Boligsiden.dk og Danmarks Statistik (POSTNR1)"
  )

print(graf_bycat_box)
