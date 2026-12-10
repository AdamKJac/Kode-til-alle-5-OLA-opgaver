#=================================================================
# Opgave 3.5 - Automate: monitor an area for circling planes
#=================================================================
library(dplyr)
library(emayili)

source("util.R")       # getToken()
source("functions.R")  # hent_states(), hent_track(), beregn_max_drej()

#===============================================================================
# Indstillinger
#===============================================================================

# Overvågningsområde over Danmark
box_danmark <- c(
  lamin = 54.546494, lamax = 57.912978,
  lomin = 7.294922,  lomax = 12.568359
)

turn_limit <- 300 # Samme tærskel som i Opgave 3.4
window_min <- 20

# Sæt testmode = TRUE for også at teste på circjet*.rds-filerne
testmode   <- FALSE
circfolder <- "."

# Mailindstillinger (skift mail_to til "sigint-20@fe.dk" ved rigtig drift)
mail_from <- "adam.jacobsen.2002@gmail.com"
mail_to   <- "adam.jacobsen.2002@gmail.com"
send_mail <- TRUE

# Output-mappe og tidsstempel til filnavn og log
outfolder <- "monitor_output"
if (!dir.exists(outfolder)) dir.create(outfolder)

runtime <- format(Sys.time(), "%Y-%m-%d_%H%M") # Fx 2026-11-19_1730

#===============================================================================
# Henter alle fly og deres tracks i området
#===============================================================================

token   <- getToken()
statedf <- hent_states(box_danmark, token)
icaov   <- if (nrow(statedf) > 0) statedf$icao24 else character(0)

message("Fly i området lige nu: ", length(icaov))

tracks <- list()
for (i in seq_along(icaov)) {
  icao <- icaov[i]
  message(i, " af ", length(icaov), ": ", icao)
  
  trackdf <- tryCatch(
    hent_track(icao, token),
    error = function(e) {
      message("  Sprunget over pga. fejl: ", conditionMessage(e))
      NULL
    }
  )
  
  if (!is.null(trackdf) && nrow(trackdf) > 2) {
    tracks[[icao]] <- trackdf
  }
  
  Sys.sleep(1)
}

# Ved testmode tilføjes de kendte cirklende fly, så der altid er noget at sende
if (testmode) {
  circfiles <- list.files(path = circfolder, pattern = "^circjet.*\\.rds$", full.names = TRUE)
  for (fil in circfiles) {
    tracks[[paste0("TEST_", basename(fil))]] <- readRDS(fil)
  }
}

#===============================================================================
# Kører myOwnAlg (beregn_max_drej) på hvert track
#===============================================================================

checklist <- list()
for (navn in names(tracks)) {
  df <- tracks[[navn]]
  sidste_raekke <- nrow(df)
  
  checklist[[navn]] <- data.frame(
    icao      = df$icao24[1],
    callsign  = trimws(df$callsign[1]),
    maxturn   = round(beregn_max_drej(df, window_min)),
    last_lat  = df$lat[sidste_raekke],
    last_lng  = df$lng[sidste_raekke],
    last_seen = format(as.POSIXct(df$time[sidste_raekke], origin = "1970-01-01"), "%Y-%m-%d %H:%M"),
    test      = startsWith(navn, "TEST_")
  )
}

checked <- bind_rows(checklist)

suspicious <- if (nrow(checked) > 0) {
  checked |> filter(maxturn >= turn_limit)
} else {
  data.frame()
}

message("Mistænkelige fly fundet: ", nrow(suspicious))
print(suspicious)

#===============================================================================
# Gemmer listen som CSV-fil med tidsstempel
#===============================================================================

outfile <- file.path(outfolder, paste0("suspicious_", runtime, ".csv"))
write.csv(suspicious, file = outfile, row.names = FALSE, na = "")
message("Gemte fil: ", outfile)

#===============================================================================
# Sender mail hvis der er mistænkelige fly
#===============================================================================

mailstatus <- "not sent (no suspicious planes)"

if (send_mail && nrow(suspicious) > 0) {
  password <- Sys.getenv("GMAIL_APP_PW") # Læses sikkert fra .Renviron
  
  if (password == "") {
    mailstatus <- "not sent (GMAIL_APP_PW missing)"
  } else {
    linjer <- paste(
      suspicious$callsign, suspicious$icao,
      "- turned", suspicious$maxturn, "deg in", window_min, "min",
      "- last seen", suspicious$last_seen,
      "at", round(suspicious$last_lat, 3), round(suspicious$last_lng, 3)
    )
    
    body <- paste0(
      "Suspicious (circling) planes found ", runtime, ":\n\n",
      paste(linjer, collapse = "\n")
    )
    
    email <- envelope(
      from    = mail_from,
      to      = mail_to,
      subject = paste("Circling planes", runtime),
      text    = body
    ) |>
      attachment(path = outfile)
    
    smtp <- server(
      host     = "smtp.gmail.com",
      port     = 465,
      username = mail_from,
      password = password
    )
    
    mailstatus <- tryCatch({
      smtp(email)
      "sent"
    }, error = function(e) {
      paste("FAILED:", conditionMessage(e))
    })
  }
}

message("Email status: ", mailstatus)

#===============================================================================
# Skriver én linje til logfilen
#===============================================================================

logline <- paste(
  runtime,
  "| planes:", length(icaov),
  "| tracks:", length(tracks),
  "| suspicious:", nrow(suspicious),
  "| email:", mailstatus
)

cat(logline, "\n", file = file.path(outfolder, "monitor_log.txt"), append = TRUE)