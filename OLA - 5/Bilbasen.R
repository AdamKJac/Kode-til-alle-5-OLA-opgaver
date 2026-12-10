library(rvest)
library(chromote)
library(dplyr)
library(stringr)
library(tidyr)

#===============================================================================
# Trin 1 - Web Scraping af annoncer på BilBasen
#===============================================================================

base_url_start <- "https://www.bilbasen.dk/brugt/bil/polestar?fuel=3&includeengroscvr=true&includeleasing=false&page="
sider_der_skal_scrapes <- 1:35
alle_elbiler_liste <- list()

# Starter Chromote i headless-tilstand uden b$view()
b <- ChromoteSession$new()
b$Page$navigate(paste0(base_url_start, "1"))

for (i in sider_der_skal_scrapes) {
  url <- paste0(base_url_start, i)
  message("Trin 1: Scraper side ", i, " - ", url)
  
  b$Page$navigate(url)
  Sys.sleep(5) 
  
  html <- b$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  page <- read_html(html)
  
  annoncer <- page |> html_elements('[data-e2e="search-result-card"]')
  
  if (length(annoncer) == 0) break
  
  titler <- annoncer |> html_element('[data-e2e="search-result-make-model"]') |> html_text2()
  priser_raw <- annoncer |> html_element('[data-e2e="search-result-price"]') |> html_text2()
  detaljer_raw <- annoncer |> html_element('[class^="Listing_details"]') |> html_text2()
  features_raw <- annoncer |> html_element('[class^="Listing_properties"]') |> html_text2()
  forhandler_raw <- annoncer |> html_element('[class^="Listing_location"]') |> html_text2()
  
  links_raw <- annoncer |> html_element('[data-e2e="search-result-link"]') |> html_attr("href")
  fulde_links <- ifelse(str_starts(links_raw, "/"), paste0("https://www.bilbasen.dk", links_raw), links_raw)
  bil_id <- str_extract(links_raw, "\\d+$")
  
  df_side <- data.frame(
    carid = bil_id, Titel = titler, Pris_raw = priser_raw, 
    Detaljer_raw = detaljer_raw, Features_raw = features_raw, 
    Forhandler = forhandler_raw, Link = fulde_links, 
    scrapedate = as.Date(Sys.Date()), stringsAsFactors = FALSE
  )
  
  alle_elbiler_liste[[i]] <- df_side
  Sys.sleep(sample(3:5, 1))
}

# Lukker browseren for at frigive RAM på serveren
b$close()

# Samler & renser Trin 1 data
rå_data <- bind_rows(alle_elbiler_liste) |> filter(!is.na(Titel))

færdig_elbil_data <- rå_data |> 
  mutate(
    Pris = as.numeric(str_remove_all(Pris_raw, "[^0-9]")),
    Kilometer_tekst = str_extract(Detaljer_raw, "\\d{1,3}(\\.\\d{3})*(?=\\s*(?i)km(?! rækkevidde))"),
    Kilometer = as.numeric(str_remove_all(Kilometer_tekst, "\\.")),
    Registrering = str_extract(Detaljer_raw, "\\d{1,2}/\\d{4}"),
    Aargang = as.numeric(str_extract(Registrering, "\\d{4}")),
    Raekkevidde_ny = as.numeric(str_extract(Detaljer_raw, "\\d+(?=\\s*(?i)km rækkevidde)")),
    Raekkevidde_gammel = as.numeric(str_extract(Features_raw, "\\d+(?=\\s*(?i)km)")),
    Raekkevidde_km = coalesce(Raekkevidde_ny, Raekkevidde_gammel)
  ) |> 
  select(carid, Titel, Aargang, Registrering, Kilometer, Pris, Raekkevidde_km, Forhandler, Link, scrapedate)

print(paste("Trin 1 fuldført. Fandt", nrow(færdig_elbil_data), "biler."))

#===============================================================================
# Rensning af Bilbasen data
#===============================================================================

df <- færdig_elbil_data

# Konverterer tomme strenge til ægte NA-værdier
df <- df |> 
  mutate(across(where(is.character), ~na_if(str_trim(.), "")))

# Opdeler "Titel" til Mærke og Variant
df <- df |>
  separate(Titel, into = c("Mærke", "Variant"), sep = " ", extra = "merge", fill = "right") |>
  mutate(Variant = str_squish(str_replace_all(Variant, "\r\n", " ")))

# Opdeler "Registrering" til Måned og År
df <- df |>
  separate(Registrering, into = c("Registrering_Måned", "Registrering_År"), sep = "/", convert = TRUE, fill = "right")

# Opdeler "Forhandler" til By og Område
df <- df |>
  separate(Forhandler, into = c("Forhandler_By", "Forhandler_Område"), sep = ",\\s*", extra = "merge", fill = "right")

# Omdøbning og datatyper
df_renset <- df |>
  rename(Kilometer_kørt = Kilometer) |>
  mutate(
    carid = as.numeric(carid),
    Aargang = as.numeric(Aargang)
  )

#===============================================================================
# Automatisk opdatering af Bil_Detaljer og Bil_Priser (A: Nye, B: Prisændring, C: Solgt)
#===============================================================================

source("connect.R") # Opretter forbindelsen 'con'

# Klargør dagens scrapede data (sikrer unikke carid og korrekte navne)
dagens_data <- df_renset |>
  mutate(
    carid = as.character(carid),
    scrapedato = as.Date(scrapedate)
  ) |>
  rename(Pris_DKK = Pris) |>
  distinct(carid, .keep_all = TRUE)

# Henter nuværende aktive biler (ikke solgte) og deres seneste pris fra databasen
db_tilstand <- dbGetQuery(con, "
  SELECT p.carid, p.Pris_DKK 
  FROM Bil_Priser p
  INNER JOIN (
    SELECT carid, MAX(pris_id) AS seneste_id 
    FROM Bil_Priser 
    GROUP BY carid
  ) nyeste ON p.pris_id = nyeste.seneste_id
  WHERE p.solgt = FALSE
")

# --- A) NYE BILER (Findes i dagens scrape, men ikke i Bil_Detaljer) ---
eksisterende_stamdata <- dbGetQuery(con, "SELECT carid FROM Bil_Detaljer")$carid

nye_biler <- dagens_data |>
  filter(!(carid %in% eksisterende_stamdata))

if (nrow(nye_biler) > 0) {
  dbWriteTable(
    con, "Bil_Detaljer",
    nye_biler |> select(
      carid, Mærke, Variant, Registrering_Måned, Registrering_År,
      Kilometer_kørt, Forhandler_By, Forhandler_Område, Link
    ),
    append = TRUE, row.names = FALSE
  )
  
  dbWriteTable(
    con, "Bil_Priser",
    nye_biler |> select(carid, Pris_DKK, scrapedato) |> mutate(solgt = FALSE),
    append = TRUE, row.names = FALSE
  )
}

# --- B) PRISÆNDRINGER (Eksisterende aktive biler hvor prisen har ændret sig) ---
aendrede_priser <- dagens_data |>
  inner_join(db_tilstand, by = "carid") |>
  filter(Pris_DKK.x != Pris_DKK.y)

if (nrow(aendrede_priser) > 0) {
  dbWriteTable(
    con, "Bil_Priser",
    aendrede_priser |> 
      select(carid, Pris_DKK = Pris_DKK.x, scrapedato) |> 
      mutate(solgt = FALSE),
    append = TRUE, row.names = FALSE
  )
}

# --- C) SOLGTE BILER (Var aktive i databasen, men er væk fra dagens scrape) ---
solgte_biler <- db_tilstand |>
  filter(!(carid %in% dagens_data$carid))

if (nrow(solgte_biler) > 0) {
  ids <- paste(sprintf("'%s'", solgte_biler$carid), collapse = ", ")
  dbExecute(con, paste0("UPDATE Bil_Priser SET solgt = TRUE WHERE carid IN (", ids, ")"))
}

# --- Logning til bilbasen.log ---
cat(sprintf(
  "[%s] Kørsel fuldført | Scrapet: %d | Nye: %d | Prisændringer: %d | Solgt: %d\n",
  Sys.time(), nrow(dagens_data), nrow(nye_biler), nrow(aendrede_priser), nrow(solgte_biler)
))

dbDisconnect(con)