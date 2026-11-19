library(ggplot2)
library(tidyr)

## Fast startværdi ----
set.seed(123)

## Indlæsning ----
boligsiden_raw <- read.csv("boligsiden.csv", colClasses = "character")

boligsiden <- boligsiden_raw

## Fælles udseende for alle plots ----
tema_faelles <- theme_minimal(base_size = 12) +
  theme(legend.position       = "none",
        plot.title            = element_text(face = "bold"),
        plot.subtitle         = element_text(colour = "grey40"),
        plot.caption          = element_text(hjust = 0, colour = "grey40"),
        plot.caption.position = "plot",
        panel.grid.minor      = element_blank())

## Hjælpefunktion: tekst til tal ----
til_tal <- function(x) {
  x <- gsub(" kr.", "", x, fixed = TRUE)
  x <- gsub(".", "", x, fixed = TRUE)
  as.numeric(x)
}

# Opgave 1.1 - Find data 

## 1.1a Find de to huse ----
subset(boligsiden, postnr == "8230" & vejnr == "106")
subset(boligsiden, postnr == "7100" & vejnr == "20")

## 1.1b Passer pris og kvmpris sammen? ----
tjek <- data.frame(
  adresse = c("Tousvej 106 (csv)", "Tousvej 106 (Boligsiden)",
              "Egevej 20 (csv)",   "Egevej 20 (Boligsiden)"),
  pris    = c(til_tal(boligsiden_raw$pris[71]),   5998000,
              til_tal(boligsiden_raw$pris[2202]), 4795000),
  kvmpris = c(til_tal(boligsiden_raw$kvmpris[71]),   41595,
              til_tal(boligsiden_raw$kvmpris[2202]), 24922)
)
tjek$implicit_areal <- round(tjek$pris / tjek$kvmpris, 1)
tjek

# Opgave 1.2 - Vælg 

subset(boligsiden, opført == "2023" & vejnr == "6"   & postnr == "8370")
subset(boligsiden, opført == "1985" & vejnr == "156" & postnr == "5220")

# Opgave 1.3 - Beskriv variabler 

## 1.3a Antal NA pr. variabel ----
colSums(is.na(boligsiden))

## 1.3b Mangler adressen i de samme rækker? ----
mangler_adresse <- is.na(boligsiden$vej) & is.na(boligsiden$vejnr) &
  is.na(boligsiden$postnr) & is.na(boligsiden$by)
sum(mangler_adresse)

round(mean(mangler_adresse) * 100, 1)

## 1.3c Helt tomme rækker ----
sum(rowSums(is.na(boligsiden)) == ncol(boligsiden))

## 1.3d Er adressen en unik nøgle? ----
sum(duplicated(boligsiden[, c("vej","vejnr","postnr")]) & !is.na(boligsiden$vej))

## 1.3e Ser boligerne uden adresse anderledes ud? ----
summary(as.numeric(boligsiden$størrelse)[mangler_adresse])
summary(as.numeric(boligsiden$størrelse)[!mangler_adresse])

median(til_tal(boligsiden_raw$pris)[mangler_adresse],    na.rm = TRUE)
median(til_tal(boligsiden_raw$pris)[!mangler_adresse],   na.rm = TRUE)
median(til_tal(boligsiden_raw$kvmpris)[mangler_adresse],  na.rm = TRUE)
median(til_tal(boligsiden_raw$kvmpris)[!mangler_adresse], na.rm = TRUE)

## 1.3f Hvad betyder NA i liggetid? ----
table(boligsiden$liggetid, useNA = "ifany")

