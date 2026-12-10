library(rvest)
library(chromote)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)

# Starter en browser
b <- ChromoteSession$new()

# Udvider den browseren til 1920x1080 så vi kkan se alle tilbud
b$Emulation$setDeviceMetricsOverride(width = 1920, height = 1080, deviceScaleFactor = 1, mobile = FALSE)

# Går til Power-kampagnesiden
url <- "https://www.power.dk/kampagne/aktuelt/"
b$Page$navigate(url)
b$view()

# Giver browseren tid til at hente data ned og bygge produkterne på skærmen
message("Venter på at Power bygger siden...")
Sys.sleep(8) # Lidt ekstra tid for at være sikker

# Træker den færdigbyggede HTML ud
html <- b$Runtime$evaluate("document.documentElement.outerHTML")$result$value
page <- read_html(html)

# Finder alle produkt-containere på siden
power_tilbud <- page |> html_elements("article.product-item")

# Udtræker dataen fra de specifikke elementer
df_power_raa <- data.frame(
  Navn = power_tilbud |> html_element("h3.h6") |> html_text2(),
  
# Vi målretter den skjulte aria-label, der indeholder den rigtige tekst
  Stjerner = power_tilbud |> html_element("div[role='img']") |> html_attr("aria-label"),
  
# SPAR mærkatet
  Besparelse = power_tilbud |> html_element("div.savings-label") |> html_text2(),
  
# Den aktuelle pris
  Pris = power_tilbud |> html_element("data.main-price") |> html_text2(),
  
# Førpris og datoperiode
  Foerpris_og_dato = power_tilbud |> html_element("pwr-product-previous-price-disclaimer div.text-truncate") |> html_text2(),
  
# Lagerstatus 
  Lagerstatus = power_tilbud |> html_element("pwr-product-stock-label span") |> html_text2(),
  
# Henter de tre specifikations-linjer. Vi bruger sapply for at samle de tre linjer (subtitle-2) med et komma
  Specifikationer = sapply(power_tilbud, function(node) {
# Finder alle de små info-linjer inde i den specifikke bil
    info_linjer <- node |> html_elements(".product-item-arguments-container .subtitle-2") |> html_text2()
# Samler dem til én pæn tekststreng adskilt af komma
    paste(info_linjer, collapse = ", ")
  }),
  
  stringsAsFactors = FALSE
)

# Luker browseren
b$close()

View(df_power_raa)

# Renser dataene så vi får rene tal og datoer
df_power_renset <- df_power_raa |>
  mutate(
# Trækker navnet ud. Fanger et tal efterfulgt af "GB" (eks. "128 GB")
    Kapacitet_GB = str_extract(Navn, "\\d+\\s?GB"),
    
# Fanger teksten EFTER det sidste komma (eks. "sort", "grå"). Giver NA hvis der intet komma er.
    Farve = str_extract(Navn, "(?<=, )[^,]+$"),
    
# Renser selve Navn for farven (klipper alt væk fra og med det sidste komma), så navnet er pænt
    Navn = str_remove(Navn, ",\\s*[^,]+$"),
    
# TALKONVERTERING
    Besparelse_kr = as.numeric(str_remove_all(Besparelse, "[^0-9]")),
    Pris_kr = as.numeric(str_remove_all(Pris, "[^0-9]")),
    Foerpris_kr = as.numeric(str_remove_all(str_extract(Foerpris_og_dato, "(?<=Førpris: )[0-9\\.]+"), "\\.")),
    Startdato = str_extract(Foerpris_og_dato, "\\d{1,2}/\\d{1,2}"),
    Slutdato = str_extract(Foerpris_og_dato, "(?<=- )\\d{1,2}/\\d{1,2}"),
    
# Trækker stjernetallet ud (eks. "Bedømmelse 4,4 ud af 5" -> 4.4) Konverterer det danske komma til punktum, så R forstår det som et decimaltal
    Stjerner_tal = as.numeric(str_replace(str_extract(Stjerner, "\\d+,\\d+"), ",", "."))
  ) |>
  
# OPDELING AF SPECIFIKATIONER. Vi deler kolonnen op i 3 nye (Spec_1, Spec_2, Spec_3) der hvor den møder ", • "
  separate(Specifikationer, into = c("Spec_1", "Spec_2", "Spec_3"), sep = ", • ", extra = "merge", fill = "right") |>
  
# Fjerner den allersidste rest af punkttegn fra den første specifikation
  mutate(Spec_1 = str_remove(Spec_1, "^• ")) |> 
  
# Fjerner de oprindelige, rodede kolonner vi ikke længere har brug for
  select(-Besparelse, -Pris, -Foerpris_og_dato, -Stjerner) |>
  
# OPsætter vores dataframe i en naturlig rækkefølge
  select(
    Navn,
    Pris_kr,
    Besparelse_kr,
    Foerpris_kr,
    Startdato,
    Slutdato,
    Stjerner_tal,
    Farve,
    Kapacitet_GB,
    Lagerstatus,
    Spec_1,
    Spec_2,
    Spec_3
  )

# Gemmer en CSV-fil
write.csv(df_power_renset, file = "power_tilbud_1.3.csv", row.names = FALSE, na = "")

# Gemmer en RDS-fil
write_rds(df_power_renset, "Power_tilbud.rds")