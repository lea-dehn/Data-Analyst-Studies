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

# Opgave 2.1 - Beskrivende statistik 

## 2.1a Før rensning ----
summary(boligsiden)

## 2.1b Rensning ----
boligsiden$pris      <- til_tal(boligsiden_raw$pris)
boligsiden$kvmpris   <- til_tal(boligsiden_raw$kvmpris)
boligsiden$mdudg     <- til_tal(boligsiden_raw$mdudg)
boligsiden$grund     <- til_tal(boligsiden_raw$grund)
boligsiden$størrelse <- as.numeric(boligsiden_raw$størrelse)
boligsiden$værelser  <- as.numeric(boligsiden_raw$værelser)
boligsiden$opført    <- as.numeric(boligsiden_raw$opført)

boligsiden$postnr    <- as.factor(boligsiden_raw$postnr)

## 2.1c Ny variabel: alder ----
boligsiden$alder <- 2026 - boligsiden$opført

## 2.1d Efter rensning ----
summary(boligsiden)

## 2.1e Kontrol: kom der nye NA? ----
numeriske <- c("pris", "kvmpris", "mdudg", "grund",
               "størrelse", "værelser", "opført")

na_kontrol <- data.frame(
  variabel = numeriske,
  na_foer  = colSums(is.na(boligsiden_raw[, numeriske])),
  na_efter = colSums(is.na(boligsiden[, numeriske]))
)
na_kontrol$nye_na <- na_kontrol$na_efter - na_kontrol$na_foer
na_kontrol

## 2.1f Median, gennemsnit og standardafvigelse ----
vars <- c("pris", "kvmpris", "størrelse")

beskrivende <- data.frame(
  variabel = vars,
  median   = sapply(vars, function(v) median(boligsiden[[v]], na.rm = TRUE)),
  middel   = sapply(vars, function(v) mean(boligsiden[[v]],   na.rm = TRUE)),
  std_afv  = sapply(vars, function(v) sd(boligsiden[[v]],     na.rm = TRUE))
)
beskrivende[, 2:4] <- round(beskrivende[, 2:4])
beskrivende

## 2.1g Outliers ----
boligsiden[which.min(boligsiden$opført), ]
boligsiden[which.min(boligsiden$størrelse), ]
boligsiden[which.max(boligsiden$pris), ]

sum(boligsiden$pris > 20000000, na.rm = TRUE)

## 2.1h Hvordan er kvmpris beregnet? ----
egen_kvmpris <- boligsiden$pris / boligsiden$størrelse
summary(egen_kvmpris - boligsiden$kvmpris)
mean(abs(egen_kvmpris - boligsiden$kvmpris) < 100, na.rm = TRUE)

# Opgave 2.2 - Korrelation

## 2.2a Korrelation mellem størrelse og pris ----
cor(boligsiden$størrelse, boligsiden$pris, use = "complete.obs")

## 2.2b Punktplot ----
ggplot(boligsiden, aes(x = størrelse, y = pris / 1000000)) +
  geom_point(alpha = 0.3, colour = "#12263F", na.rm = TRUE) +
  labs(x = "Boligareal (m2)",
       y = "Pris (mio. kr.)",
       title    = "Størrelse og pris for boliger til salg",
       subtitle = "Svag positiv sammenhæng (r = 0,29)",
       caption  = "Kilde: boligsiden.dk (scrapede data)") +
  tema_faelles

# Opgave 2.3 - Simple regressioner 

## 2.3a De fem modeller ----
model1 <- lm(kvmpris ~ størrelse, data = boligsiden)
model2 <- lm(kvmpris ~ grund,     data = boligsiden)
model3 <- lm(kvmpris ~ værelser,  data = boligsiden)
model4 <- lm(kvmpris ~ alder,     data = boligsiden)
model5 <- lm(kvmpris ~ mdudg,     data = boligsiden)

## 2.3b Fuldt output for hver model ----
summary(model1)
summary(model2)
summary(model3)
summary(model4)
summary(model5)

## 2.3c Samlet oversigt i én tabel ----
modeller <- list(størrelse = model1, grund = model2, værelser = model3,
                 alder = model4, mdudg = model5)

oversigt <- data.frame(
  x_variabel = names(modeller),
  estimate   = sapply(modeller, function(m) coef(m)[2]),
  p_vaerdi   = sapply(modeller, function(m) summary(m)$coefficients[2, 4]),
  r2         = sapply(modeller, function(m) summary(m)$r.squared),
  n          = sapply(modeller, nobs)
)
oversigt$estimate <- round(oversigt$estimate, 3)
oversigt$r2       <- round(oversigt$r2, 4)
oversigt$p_vaerdi <- format.pval(oversigt$p_vaerdi, digits = 3)
rownames(oversigt) <- NULL
oversigt

## 2.3d Korrelationsmatrix ----
cor(boligsiden[, c("kvmpris","størrelse","grund","værelser","alder","mdudg")],
    use = "complete.obs")

## 2.3e Model 6: ligger boligen i en storby? ----
pn <- as.numeric(as.character(boligsiden$postnr))

er_storby <- (pn >= 1000 & pn <= 2999) |
  (pn >= 8000 & pn <= 8270) |
  (pn >= 5000 & pn <= 5270) |
  (pn >= 9000 & pn <= 9220)

boligsiden$storby <- factor(ifelse(er_storby, "storby", "resten"),
                            levels = c("resten", "storby"))

table(boligsiden$storby, useNA = "ifany")

tapply(boligsiden$kvmpris, boligsiden$storby, median, na.rm = TRUE)

model6 <- lm(kvmpris ~ storby, data = boligsiden)
summary(model6)
nobs(model6)

medianer <- data.frame(
  storby = factor(c("resten", "storby"), levels = c("resten", "storby")),
  median = as.numeric(tapply(boligsiden$kvmpris, boligsiden$storby,
                             median, na.rm = TRUE))
)
medianer$etiket <- paste0("Median: ",
                          format(round(medianer$median),
                                 big.mark = ".", decimal.mark = ","),
                          " kr.")

ggplot(subset(boligsiden, !is.na(storby)),
       aes(x = storby, y = kvmpris / 1000, fill = storby)) +
  geom_boxplot(na.rm = TRUE, outlier.alpha = 0.4) +
  geom_label(data = medianer,
             aes(x = storby, y = median / 1000, label = etiket),
             fill = "white", vjust = -0.6, size = 3.5, fontface = "bold") +
  scale_fill_manual(values = c("resten" = "#7A93B3", "storby" = "#C9963F")) +
  scale_x_discrete(labels = c("resten" = "Resten af landet",
                              "storby" = "De fire største byer")) +
  labs(x = NULL,
       y = "Kvadratmeterpris (1.000 kr.)",
       title    = "Kvadratmeterpris i storby og resten af landet",
       subtitle = "Medianen er ca. tre gange højere i de fire største byer",
       caption  = "Kilde: boligsiden.dk (scrapede data)") +
  tema_faelles

## 2.3f Supplerende analyse: multipel regression (model 7) ----
model7 <- lm(kvmpris ~ storby + størrelse + grund + værelser + alder,
             data = boligsiden)
summary(model7)
nobs(model7)

# Opgave 2.4 - Korrelation og regression 

r_mdudg <- cor(boligsiden$mdudg, boligsiden$kvmpris, use = "complete.obs")

r_mdudg
r_mdudg^2
summary(model5)$r.squared

# Opgave 3.1 - Funktion til terninger 

die <- 1:6

## 3.1a Funktionen ----
roll_dice <- function(n) {
  sample(die, size = n, replace = TRUE)
}

## 3.1b 25.000 kast ----
dice <- roll_dice(25000)

## 3.1c Antal og andel af femmere ----
Antal_5ere      <- sum(dice == 5)
sandsynlighed_5 <- mean(dice == 5)

Antal_5ere
sandsynlighed_5
1/6

# Opgave 3.2 - Plot I 

## 3.2a Funktion: 6 terninger ----
tern6 <- function() {
  dice6 <- sample(die, size = 6, replace = TRUE)
  sum(dice6)
}

## 3.2b Hjælpefunktion: fordeling i procent ----
lav_fordeling <- function(resultater) {
  f <- as.data.frame(table(resultater))
  names(f)  <- c("sum", "antal")
  f$sum     <- as.numeric(as.character(f$sum))
  f$procent <- f$antal / sum(f$antal) * 100
  f
}

## 3.2c Hjælpefunktion: plot ----
plot_fordeling <- function(f, titel, undertitel) {
  soejle21 <- f[f$sum == 21, ]
  soejle21$etiket <- paste0(format(round(soejle21$procent, 1),
                                   decimal.mark = ","), " %")
  
  ggplot(f, aes(x = sum, y = procent, fill = sum == 21)) +
    geom_col() +
    geom_text(data = soejle21, aes(label = etiket),
              vjust = -0.5, fontface = "bold", colour = "#C9963F") +
    scale_fill_manual(values = c("FALSE" = "#12263F", "TRUE" = "#C9963F")) +
    scale_x_continuous(breaks = seq(6, 36, 3)) +
    coord_cartesian(ylim = c(0, 11)) +
    labs(x = "Sum af 6 terninger",
         y = "Andel af kast (%)",
         title    = titel,
         subtitle = undertitel,
         caption  = "Kilde: egen simulation i R") +
    tema_faelles
}

## 3.2d 10.000 kast ----
resultater   <- replicate(10000, tern6())
fordeling10k <- lav_fordeling(resultater)

plot_fordeling(fordeling10k,
               "10.000 kast med 6 terninger",
               "Den forventede sum er 21 (markeret)")

# Opgave 3.3 - Plot II

## 3.3a 1.000.000 kast ----
resultater2 <- replicate(1000000, tern6())
fordeling1m <- lav_fordeling(resultater2)

plot_fordeling(fordeling1m,
               "1.000.000 kast med 6 terninger",
               "Flere kast reducerer den tilfældige variation")

## 3.3b Gennemsnit vs. sandsynlighed ----
mean(resultater2)
mean(resultater2 == 21)

# Opgave 3.4 - Lav dine egne data 

tal <- c(1, 2, 3, 5, 6)

tilfaeldig <- sample(tal)

matrix_data <- cbind(2:6, tilfaeldig)
matrix_data

# Opgave 4.1 - Månedlige observationer 

## 4.1a Kolonnerne ----
Klasse <- rep(c("A","B","C","D"), each = 9)
Uge    <- rep(seq(1, 9), times = 4)

Score <- c(22,23,24,24,22,25,20,21,25,
           26,27,28,25,26,27,26,25,28,
           20,21,18,19,21,20,21,17,16,
           30,32,31,29,32,28,30,31,32)

## 4.1b Saml til dataframe ----
data <- data.frame(Klasse, Uge, Score)

dim(data)
head(data, 20)

# Opgave 4.2 - Kvartalsvise observationer 

## 4.2a Tom dataframe ----
data2 <- data.frame(
  Klasse = character(),
  Uge    = numeric(),
  Score  = numeric()
)

## 4.2b Loopet ----
for (i in 1:nrow(data)) {
  if (i %% 3 == 0) {
    ny_raekke <- data.frame(
      Klasse = data$Klasse[i],
      Uge    = data$Uge[i],
      Score  = mean(data$Score[(i-2):i])
    )
    data2 <- rbind(data2, ny_raekke)
  }
}

## 4.2c Resultat ----
data2
dim(data2)

# Opgave 4.3 - Pivot
data3 <- pivot_wider(data2,
                     names_from  = Klasse,
                     values_from = Score)
data3
