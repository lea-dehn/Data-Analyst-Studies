# Opgave 3.5  lokal test af automatisk overvågning

library(httr)
library(jsonlite)
library(dplyr)
source("util.R")

# TRUE = hent nye fly fra OpenSky (bruger credits)
# FALSE = ingen API-forespørgsler

 koer_api <- FALSE

if (koer_api) {
  
  # 1. hent en frisk liste over fly i Nordsøområdet
  token <- getToken()
  if (is.null(token)) stop("Kunne ikke hente token")
  
  url <- paste0("https://opensky-network.org/api/states/all",
                "?lamin=52.055129&lamax=56.196869",
                "&lomin=-6.065140&lomax=4.305954")
  
  res <- getRawFromUrl(url, token)
  stop_for_status(res)
  
  data <- fromJSON(content(res, as = "text", encoding = "UTF-8"))
  if (is.null(data$states)) stop("Ingen fly fundet")
  states <- as.data.frame(data$states)
  
  # 2. kun fly i luften  højst 20 i testen for at spare credits
  icaoer <- unique(na.omit(states$V1[as.logical(states$V9) == FALSE]))
  icaoer <- head(icaoer, 20)
  
  # 3. opret en mappe til denne kørsel med dato og tid
  tid <- format(Sys.time(), "%Y%m%d_%H%M%S")
  mappe <- file.path("rapporter", tid)
  dir.create(mappe, recursive = TRUE, showWarnings = FALSE)
  
  # 4. hent tracks og brug vores egen algoritme
  resultater <- data.frame(icao24 = character(),
                           callsign = character(),
                           antal_punkter = integer(),
                           samlet_omgange = numeric(),
                           mistaenkt = integer())
  
  stop_hentning <- FALSE
  for (icao in icaoer) {
    # en fejl ved et fly må ikke stoppe hele kørslen
    track <- tryCatch(hentTrack(icao, token),
                      error = function(e) {
                        message("Stoppet ved ", icao, ": ", conditionMessage(e))
                        stop_hentning <<- TRUE      # stop ved fejl, fx HTTP 429
                        NULL
                      })
    if (stop_hentning) break                        # stop hentningen, men gem det vi har
    
    if (!is.null(track) && nrow(track) >= 2) {
      t <- beregnKursaendring(track)
      samlet <- sum(abs(t$kursaendring), na.rm = TRUE) / 360
      mistaenkt <- as.integer(samlet >= 2 && nrow(t) >= 50)   # vores algoritme fra 3.4
      
      resultater <- bind_rows(resultater,
                              data.frame(icao24 = icao,
                                         callsign = trimws(t$callsign[1]),
                                         antal_punkter = nrow(t),
                                         samlet_omgange = samlet,
                                         mistaenkt = mistaenkt))
    }
    Sys.sleep(1)
  }
  # 5. gem alle analyserede fly og listen over mistænkelige fly – også hvis den er tom
  mistaenkte <- resultater |> filter(mistaenkt == 1)
  
  write.csv(resultater, file.path(mappe, "alle_fly.csv"), row.names = FALSE)
  write.csv(mistaenkte, file.path(mappe, "mistaenkte_fly.csv"), row.names = FALSE)
  
  message("Analyserede tracks: ", nrow(resultater))
  message("Mistænkelige fly: ", nrow(mistaenkte))
  message("Rapport gemt i: ", mappe)
  
} else {
  message("API er slået fra - ingen nye data hentet")
}
 
 
 
 # 6. send e-mail med listen over mistænkelige fly
 send_mail <- FALSE  # TRUE i drift  sættes til FALSE for at undgå utilsigtede mails
 afsender  <- "dinmail@gmail.com"
 modtager  <- "dinmail@gmail.com"   # test til os selv  i drift: "sigint-20@fe.dk"
 
 if (send_mail) {
   library(blastula)
   
   # find den seneste rapport
   seneste <- tail(sort(list.dirs("rapporter", recursive = FALSE)), 1)
   fil <- file.path(seneste, "mistaenkte_fly.csv")
   liste <- read.csv(fil)
   
   # tekst til mailen  også hvis listen er tom
   if (nrow(liste) > 0) {
     tekst <- paste0("Der er fundet ", nrow(liste), " mistænkelige fly over Nordsøen:\n\n",
                     paste0("- ", liste$callsign, " (", liste$icao24, "), ",
                            round(liste$samlet_omgange, 1), " omgange",
                            collapse = "\n"))
   } else {
     tekst <- "Der er ikke fundet mistænkelige fly over Nordsøen ved denne kørsel."
   }
   
   mail <- compose_email(body = md(tekst),
                         footer = md(paste("Kørsel:", basename(seneste)))) |>
     add_attachment(file = fil)          # listen vedhæftes som CSV
   
   smtp_send(mail,
             to = modtager,
             from = afsender,
             subject = paste("Mistænkelige fly over Nordsøen –", basename(seneste)),
             credentials = creds_file("gmail_creds"))   # adgangskoden ligger i en separat fil
   
   message("E-mail sendt til ", modtager)
 }
 
