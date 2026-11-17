# undersøg strukturen  påvirker ikke resultaterne
normal <- readRDS("normalt_fly.rds")
cirkel <- readRDS("circjet.rds")

names(normal)   # kolonnenavne
str(normal)     # datatyper og de første værdier
nrow(normal)    # antal punkter

names(cirkel)
str(cirkel)
nrow(cirkel)



# Øvelse til opgave 3.3: kursændringer på to gemte tracks
library(dplyr)

# funktion: beregn ændringen i kurs fra forrige punkt (mellem -180 og 180 grader)
beregnKursaendring <- function(track) {
  track |>
    mutate(time = as.numeric(time),
           crs = as.numeric(crs)) |>
    arrange(time) |>                                          # sørg for tidsorden
    mutate(forrige_kurs = lag(crs),                           # kursen i forrige punkt
           kursaendring = (crs - forrige_kurs + 180) %% 360 - 180)
}

# indlæs de to gemte tracks
normal <- beregnKursaendring(readRDS("normalt_fly.rds"))
cirkel <- beregnKursaendring(readRDS("circjet.rds"))

# de første 10 ændringer for hvert fly loop
head(normal[, c("crs", "forrige_kurs", "kursaendring")], 10)
head(cirkel[, c("crs", "forrige_kurs", "kursaendring")], 10)

# standardafvigelse på kursændringen
sd(normal$kursaendring, na.rm = TRUE)
sd(cirkel$kursaendring, na.rm = TRUE)

# til sammenligning: standardafvigelse på selve kursen (påvirkes af 359°→1°-fælden)
sd(normal$crs, na.rm = TRUE)
sd(cirkel$crs, na.rm = TRUE)



# Opgave 3.4  undersøg antal omgange

library(dplyr)
source("util.R")

# find alle cirklende fly fra opgaven
filer <- list.files(pattern = "^circ.*\\.rds$")

for (f in filer) {
  
  track <- beregnKursaendring(readRDS(f))
  
  # samlet drejning med fortegn
  omgange <- sum(track$kursaendring, na.rm = TRUE) / 360
  
  # antal omgange uden fortegn
  antal_omgange <- abs(omgange)
  
  cat(f, ":", round(antal_omgange, 2), "omgange\n")
}
