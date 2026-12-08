library(httr)
library(jsonlite)
library(rvest)   # bruges i SetColnames()

# læs adgangsoplysninger fra en separat fil 
credentials <- fromJSON("credentials.json")
clientID <- credentials$clientId
clientSecret <- credentials$clientSecret

# hent et adgangstoken (lever ca. 30 minutter)
getToken <- function() {
  token <- NULL
  response <- POST(
    url = "https://auth.opensky-network.org/auth/realms/opensky-network/protocol/openid-connect/token",
    body = list(grant_type = "client_credentials",
                client_id = clientID,
                client_secret = clientSecret),
    encode = "form"
  )
  if (status_code(response) == 200) {
    svar <- content(response, as = "parsed", type = "application/json")
    token <- svar$access_token
  }
  return(token)
}

# hent rå data fra en URL – ved 401 (udløbet token) hentes nyt token, og der prøves igen
getRawFromUrl <- function(url, token) {
  rawres <- GET(url, add_headers(Authorization = paste("Bearer", token)))
  if (status_code(rawres) == 401) {
    token <- getToken()
    rawres <- GET(url, add_headers(Authorization = paste("Bearer", token)))
  }
  return(rawres)
}

# byg URL med bounding box og hent rå data
getRawFrombbox <- function(baseurl, token, lamin, lomin, lamax, lomax) {
  url <- paste0(baseurl, "?lamin=", lamin, "&lomin=", lomin,
                "&lamax=", lamax, "&lomax=", lomax)
  return(getRawFromUrl(url, token))
}

# sæt kolonnenavne på states-data (hentet fra OpenSky-dokumentationen)
SetColnames <- function(dataframe) {
  page <- read_html("https://openskynetwork.github.io/opensky-api/rest.html")
  tabs <- page |> html_elements("table") |> html_table()
  navne <- unlist(tabs[[5]]$Property)
  navne <- navne[1:(length(navne) - 1)]   # data har én kolonne mindre end tabellen
  colnames(dataframe) <- navne
  return(dataframe)
}

# simple plots af et track
Plot_lat_lng <- function(flydata) {
  plot(flydata[, "lng"], flydata[, "lat"],
       main = "Rute", xlab = "longitude", ylab = "latitude")
}

Plot_time_crs <- function(flydata) {
  plot(flydata[, "time"], flydata[, "crs"],
       main = "Kurs over tid", xlab = "tid", ylab = "kurs")
}

Plot_time_alt <- function(flydata) {
  plot(flydata[, "time"], flydata[, "alt"],
       main = "Højde over tid", xlab = "tid", ylab = "højde")
}

# rute på et interaktivt kort (kræver pakken leaflet)
MapPlot <- function(flydata) {
  leaflet::leaflet(flydata) |>
    leaflet::addTiles() |>
    leaflet::addPolylines(lat = ~lat, lng = ~lng)
}

# hent track for ét fly (giver NULL, hvis der ikke findes en rute)
hentTrack <- function(icao, token) {
  url <- paste0("https://opensky-network.org/api/tracks/all?icao24=", icao, "&time=0")
  res <- getRawFromUrl(url, token)   # ved 401 hentes nyt token, og der prøves igen
  if (status_code(res) == 429) stop("For mange forespørgsler (429) – vent og prøv igen")
  if (status_code(res) != 200) return(NULL)
  
  data <- fromJSON(content(res, as = "text", encoding = "UTF-8"))
  if (is.null(data$path)) return(NULL)   # svar uden rute
  track <- as.data.frame(data$path)
  colnames(track) <- c("time", "lat", "lng", "alt", "crs", "grd")
  track$icao24 <- data$icao24
  track$callsign <- data$callsign
  return(track)
}

# beregn ændringen i kurs fra forrige punkt (mellem -180 og 180 grader)
beregnKursaendring <- function(track) {
  track |>
    dplyr::mutate(time = as.numeric(time),
                  crs = as.numeric(crs)) |>
    dplyr::arrange(time) |>
    dplyr::mutate(forrige_kurs = dplyr::lag(crs),
                  kursaendring = (crs - forrige_kurs + 180) %% 360 - 180)
}
