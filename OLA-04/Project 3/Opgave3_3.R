# Opgave 3.3  alle fly: hent tracks og beregn standardafvigelsen på kursændringen

library(httr)
library(jsonlite)
library(dplyr)
source("util.R")

koer_api <- FALSE    # TRUE = hent nye data (bruger API-credits)  sæt til FALSE bagefter
fortsaet <- FALSE   # TRUE = fortsæt en afbrudt kørsel i stedet for at starte en ny

# hver kørsel får sin egen mappe, opkaldt efter datatidspunktet
dir.create("tracks_3_3", showWarnings = FALSE)
seneste_koersel <- function() {
  mapper <- sort(list.dirs("tracks_3_3", recursive = FALSE))
  if (length(mapper) == 0) stop("Ingen kørsler endnu – sæt koer_api til TRUE")
  mapper[length(mapper)]
}

if (koer_api) {
  token <- getToken()
  if (is.null(token)) stop("Kunne ikke hente token")
  tokentid <- Sys.time()
  
  if (fortsaet) {
    # fortsæt den seneste kørsel med samme flyliste
    mappe <- seneste_koersel()
    icaoer <- readRDS(file.path(mappe, "icaoer.rds"))
    log <- readRDS(file.path(mappe, "log.rds"))
  } else {
    # 1. frisk liste over fly i luften over Nordsøen
    url <- paste0("https://opensky-network.org/api/states/all",
                  "?lamin=52.055129&lamax=56.196869&lomin=-6.065140&lomax=4.305954")
    res <- getRawFromUrl(url, token)
    stop_for_status(res)
    data <- fromJSON(content(res, as = "text", encoding = "UTF-8"))
    if (is.null(data$states)) stop("Ingen fly i bounding boxen")
    
    states <- as.data.frame(data$states)
    icaoer <- unique(states$V1[as.logical(states$V9) == FALSE])   # V1 = icao24, V9 = on_ground
    datatid <- as.POSIXct(data$time, origin = "1970-01-01", tz = "Europe/Copenhagen")
    
    mappe <- file.path("tracks_3_3", format(datatid, "%Y%m%d_%H%M"))
    dir.create(mappe)
    saveRDS(icaoer, file.path(mappe, "icaoer.rds"))
    log <- data.frame()
    message(length(icaoer), " fly i luften kl. ", format(datatid, "%H:%M"))
  }
  
  # 2. hent track for hvert fly
  for (icao in icaoer) {
    if (icao %in% log$icao24) next                   # allerede forsøgt
    
    # nyt token efter 20 minutter (det lever ca. 30)
    if (difftime(Sys.time(), tokentid, units = "mins") > 20) {
      token <- getToken()
      tokentid <- Sys.time()
    }
    
    track <- hentTrack(icao, token)
    ok <- !is.null(track) && nrow(track) > 1
    if (ok) saveRDS(track, file.path(mappe, paste0("track_", icao, ".rds")))
    
    # log efter hver forespørgsel, så intet går tabt ved et stop
    log <- bind_rows(log, data.frame(icao24 = icao,
                                     status = ifelse(ok, "ok", "ingen rute"),
                                     tid = Sys.time()))
    saveRDS(log, file.path(mappe, "log.rds"))
    message(nrow(log), "/", length(icaoer), " ", icao, ": ", ifelse(ok, "ok", "ingen rute"))
    Sys.sleep(1)                                     # vær høflig over for API'et
  }
}

# 3. analyse af den seneste kørsel virker også uden API
mappe <- "tracks_3_3/20261114_1848"
log <- readRDS(file.path(mappe, "log.rds"))
table(log$status)

resultater <- data.frame()
for (fil in list.files(mappe, pattern = "^track_.*\\.rds$", full.names = TRUE)) {
  track <- beregnKursaendring(readRDS(fil))
  resultater <- bind_rows(resultater, data.frame(
    icao24 = track$icao24[1],
    callsign = trimws(track$callsign[1]),
    antal_punkter = nrow(track),
    sd_kursaendring = sd(track$kursaendring, na.rm = TRUE)
  ))
}

resultater <- arrange(resultater, desc(sd_kursaendring))
resultater$koersel <- basename(mappe)   # hvilken kørsel resultaterne stammer fra
print(resultater)
saveRDS(resultater, file.path(mappe, "resultater.rds"))


# 4. figur: fordeling af standardafvigelsen, med de to fly fra 3.2 som reference
library(ggplot2)

sd_normal <- sd(beregnKursaendring(readRDS("normalt_fly.rds"))$kursaendring, na.rm = TRUE)
sd_cirkel <- sd(beregnKursaendring(readRDS("circjet.rds"))$kursaendring, na.rm = TRUE)
koerseltid <- as.POSIXct(basename(mappe), format = "%Y%m%d_%H%M", tz = "Europe/Copenhagen")

# tal med dansk decimalkomma, fx 7,5
dk <- function(x) format(round(x, 1), decimal.mark = ",")

p <- ggplot(resultater, aes(x = sd_kursaendring)) +
  geom_histogram(binwidth = 2, boundary = 0, fill = "#2E6DB4", colour = "white") +
  geom_vline(xintercept = sd_normal, colour = "#D18B26", linetype = "dashed", linewidth = 0.9) +
  geom_vline(xintercept = sd_cirkel, colour = "#B34747", linetype = "dashed", linewidth = 0.9) +
  annotate("text", x = sd_normal, y = Inf, label = "Normalt fly (3.2)",
           hjust = -0.05, vjust = 1.5, size = 3.5) +
  annotate("text", x = sd_cirkel, y = Inf, label = "Cirklende fly (circjet.rds)",
           hjust = -0.05, vjust = 1.5, size = 3.5) +
  annotate("text", x = max(resultater$sd_kursaendring), y = 1,
           label = resultater$callsign[1], vjust = -0.8, size = 3.5) +
  labs(title = "Standardafvigelse på kursændringen for alle fly",
       subtitle = paste0("n = ", nrow(resultater), " fly. Stiplede linjer: normalt fly (",
                         dk(sd_normal), "°) og cirklende fly (", dk(sd_cirkel), "°)"),
       x = "Standardafvigelse på kursændring (grader)",
       y = "Antal fly",
       caption = paste("Kilde: OpenSky Network, /tracks/all, data fra",
                       format(koerseltid, "%d.%m.%Y kl. %H:%M"))) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        axis.text = element_text(colour = "black"),
        panel.grid.minor = element_blank(),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, colour = "grey30"))
print(p)
ggsave("3_3_sd.png", p, width = 8, height = 4.5, dpi = 300, bg = "white")
