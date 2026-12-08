# OLA 1 - Dataanalyse

# Navigation i RStudio: hver overskrift, der slutter med ----, bliver
# en sektion. Åbn oversigten med knappen "Outline" øverst til højre i
# scriptet (eller Ctrl+Shift+O) og klik direkte på fx "Opgave 2.3".


# Opsætning ----

## Pakker ----
# Pakker samles i toppen, så scriptet kan køres fra en ren session.
library(ggplot2)
library(tidyr)

## Indlæsning ----
# Vi indlæser alt som character, så R ikke selv gætter datatyperne.
# Punktummet i fx "41.595" er en dansk tusindtalsseparator, og R ville
# ellers læse det som et decimaltegn.
# Kun filnavnet bruges, så alle i gruppen kan køre scriptet, når
# csv-filen ligger i samme mappe som scriptet.
boligsiden_raw <- read.csv("boligsiden.csv", colClasses = "character")

# Vi arbejder på en kopi og beholder en urørt original.
boligsiden <- boligsiden_raw

## Fælles udseende for alle plots ----
# Samme tema i alle figurer. Kilden står altid nederst til venstre
# under figuren, så det er tydeligt, hvor data kommer fra.
tema_faelles <- theme_minimal(base_size = 12) +
  theme(legend.position       = "none",
        plot.title            = element_text(face = "bold"),
        plot.subtitle         = element_text(colour = "grey40"),
        plot.caption          = element_text(hjust = 0, colour = "grey40"),
        plot.caption.position = "plot",
        panel.grid.minor      = element_blank())

## Hjælpefunktion: tekst til tal ----
# Fjerner " kr." og tusindtalspunktummer og laver tekst om til tal.
# fixed = TRUE: ellers betyder "." ethvert tegn, og hele teksten slettes.
til_tal <- function(x) {
  x <- gsub(" kr.", "", x, fixed = TRUE)
  x <- gsub(".", "", x, fixed = TRUE)
  as.numeric(x)
}


# Opgave 1 - Data Science Modellen ----

## 1.1 - Find data ----
### 1.1a Find de to huse ----

hus1 <- subset(boligsiden_raw,
               vej == "tousvej" &
                 vejnr == "106" &
                 postnr == "8230")

hus2 <- subset(boligsiden_raw,
               vej == "egevej" &
                 vejnr == "20" &
                 postnr == "7100")

hus1
hus2

### 1.1b Passer pris og kvmpris sammen? ----
# Beregner det implicitte areal ud fra pris og kvmpris.

tjek <- data.frame(
  adresse = c("Tousvej 106 (csv)",
              "Tousvej 106 (Boligsiden-billede)",
              "Egevej 20 (csv)",
              "Egevej 20 (Boligsiden-billede)"),

  pris = c(til_tal(hus1$pris), 5998000,
           til_tal(hus2$pris), 4795000),

  kvmpris = c(til_tal(hus1$kvmpris), 41595,
              til_tal(hus2$kvmpris), 24922)
)

tjek$implicit_areal <- round(tjek$pris / tjek$kvmpris, 1)

tjek

## 1.2 - Vælg boliger ----

subset(boligsiden_raw,
       vej == "faurskovvej" &
         vejnr == "6" &
         postnr == "8370")

subset(boligsiden_raw,
       vej == "vaebnerhatten" &
         vejnr == "156" &
         postnr == "5220")


## 1.3 - Beskriv variabler ----

### 1.3a Antal NA pr. variabel ----
colSums(is.na(boligsiden_raw))

### 1.3b Mangler adressen i de samme rækker? ----
mangler_adresse <- is.na(boligsiden_raw$vej) & is.na(boligsiden_raw$vejnr) &
  is.na(boligsiden_raw$postnr) & is.na(boligsiden_raw$by)
sum(mangler_adresse)

# Hvor stor en del af datasættet ville forsvinde, hvis de blev fjernet?
round(mean(mangler_adresse) * 100, 1)   # procent af alle rækker

### 1.3c Helt tomme rækker ----
# ncol() i stedet for 12, så koden virker, selvom kolonnerne ændrer sig.
sum(rowSums(is.na(boligsiden_raw)) == ncol(boligsiden_raw))

### 1.3d Er adressen en unik nøgle? ----
# Samme adresse er ikke automatisk en dublet - to lejligheder kan
# ligge på samme adresse (1. th. og 1. tv.).
sum(duplicated(boligsiden_raw[, c("vej","vejnr","postnr")]) & !is.na(boligsiden_raw$vej))

### 1.3e Ser boligerne uden adresse anderledes ud? ----
# Et første tjek - ikke nok til at konkludere, at de kan fjernes uden bias.
summary(as.numeric(boligsiden_raw$størrelse)[mangler_adresse])
summary(as.numeric(boligsiden_raw$størrelse)[!mangler_adresse])

# Samme sammenligning for pris og kvmpris (median). Er boligerne uden
# adresse dyrere eller billigere end resten?
median(til_tal(boligsiden_raw$pris)[mangler_adresse],    na.rm = TRUE)
median(til_tal(boligsiden_raw$pris)[!mangler_adresse],   na.rm = TRUE)
median(til_tal(boligsiden_raw$kvmpris)[mangler_adresse],  na.rm = TRUE)
median(til_tal(boligsiden_raw$kvmpris)[!mangler_adresse], na.rm = TRUE)

### 1.3f Hvad betyder NA i liggetid? ----
# NA kan muligvis betyde 0 dages liggetid.
table(boligsiden_raw$liggetid, useNA = "ifany")


## 1.4 - Research goal ----
# Besvares i rapporten.
