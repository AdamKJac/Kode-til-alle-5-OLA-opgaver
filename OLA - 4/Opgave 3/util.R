library(httr)
library(jsonlite)

user_name <- "cph-aj605@stud.ek.dk"
client_id <- "cph-aj605@stud.ek.dk-api-client"
client_secret <- "7nXEA7eYcfGOzZTvGSBVeo3UrtpK2rPI"

# Request an access token

getToken <- function() {
  token=NULL
  response <- POST(
    url = "https://auth.opensky-network.org/auth/realms/opensky-network/protocol/openid-connect/token",
    body = list(
      grant_type = "client_credentials",
      client_id = client_id,
      client_secret = client_secret
    ),
    encode = "form"
  )
  
  # Parse the JSON response
  response$status_code
  if (response$status_code == 200) {
    content <- content(response, as = "parsed", type = "application/json")
    token <- content$access_token
  }
  return(token)
}

