library(httr)
library(jsonlite)

clientId="ida.eec@gmail.com-api-client"
clientSecret="Zgle4QT8QpMjv1CyDCerzYaQTwjcMypS"

# Anmode om adgangsnøgle til OpenSky API
getToken <- function() {
  token=NULL
  response <- POST(
    url = "https://auth.opensky-network.org/auth/realms/opensky-network/protocol/openid-connect/token",
    body = list(
      grant_type = "client_credentials",
      client_id = clientId,
      client_secret = clientSecret
    ),
    encode = "form"
  )
  response$status_code
  if (response$status_code == 200) {
    content <- content(response, as = "parsed", type = "application/json")
    token <- content$access_token
  }
  return(token)
}
