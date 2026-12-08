# Opgave 2 - Korrelation og simpel lineær regression ----

## 2.1 - Beskrivende statistik ----


# Opsætning ----

## Pakker ----
library(ggplot2)

## Indlæsning af data ----
boligsiden_raw <- read.csv("boligsiden.csv",
                           colClasses = "character")

boligsiden <- boligsiden_raw

## Kontrol af datasættet ----
dim(boligsiden_raw)
names(boligsiden_raw)
head(boligsiden_raw)
str(boligsiden_raw)

## Hjælpefunktion ----
til_tal <- function(x) {
  x <- gsub(" kr.", "", x, fixed = TRUE)
  x <- gsub(".", "", x, fixed = TRUE)
  as.numeric(x)
}

## Fælles tema ----
tema_faelles <- theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(colour = "grey40"),
    plot.caption = element_text(hjust = 0, colour = "grey40"),
    plot.caption.position = "plot",
    panel.grid.minor = element_blank()
  )
### 2.1a Før rensning ----
summary(boligsiden_raw)   # alt er tekst

### 2.1b Rensning ----
# Vi renser altid ud fra boligsiden_raw, så det kan gentages sikkert.
boligsiden <- boligsiden_raw
boligsiden$pris      <- til_tal(boligsiden_raw$pris)
boligsiden$kvmpris   <- til_tal(boligsiden_raw$kvmpris)
boligsiden$mdudg     <- til_tal(boligsiden_raw$mdudg)
boligsiden$grund     <- til_tal(boligsiden_raw$grund)
boligsiden$størrelse <- as.numeric(boligsiden_raw$størrelse)
boligsiden$værelser  <- as.numeric(boligsiden_raw$værelser)
boligsiden$opført    <- as.numeric(boligsiden_raw$opført)

# postnr er en kategori, ikke en talværdi. Vi bruger den ikke i
# regressionerne, fordi nogle postnumre kun har få observationer.
boligsiden$postnr    <- as.factor(boligsiden_raw$postnr)

### 2.1c Ny variabel: alder ----
# Boligens alder er lettere at fortolke end byggeåret.
# Dataår: 2026 (projektets data).
boligsiden$alder <- 2026 - boligsiden$opført

### 2.1d Efter rensning ----
summary(boligsiden)

### 2.1e Kontrol: kom der nye NA? ----
# Hvis konverteringen fejlede, ville der komme NYE NA-værdier.
numeriske <- c("pris", "kvmpris", "mdudg", "grund",
               "størrelse", "værelser", "opført")

na_kontrol <- data.frame(
  variabel = numeriske,
  na_foer  = colSums(is.na(boligsiden_raw[, numeriske])),
  na_efter = colSums(is.na(boligsiden[, numeriske]))
)
na_kontrol$nye_na <- na_kontrol$na_efter - na_kontrol$na_foer
na_kontrol        # nye_na skal være 0 for alle

### 2.1f Median, gennemsnit og standardafvigelse ----
# Gennemsnit = hvor ligger data?
# Standardafvigelse = hvor meget spreder data sig omkring gennemsnittet?
vars <- c("pris", "kvmpris", "størrelse")

beskrivende <- data.frame(
  variabel = vars,
  median   = sapply(vars, function(v) median(boligsiden[[v]], na.rm = TRUE)),
  middel   = sapply(vars, function(v) mean(boligsiden[[v]],   na.rm = TRUE)),
  std_afv  = sapply(vars, function(v) sd(boligsiden[[v]],     na.rm = TRUE))
)
beskrivende[, 2:4] <- round(beskrivende[, 2:4])
beskrivende

### 2.1g Outliers ----
# En outlier er ikke automatisk en fejl - den skal undersøges først.
boligsiden[which.min(boligsiden$opført), ]      # opført = 1200
boligsiden[which.min(boligsiden$størrelse), ]   # størrelse = 10 m2
boligsiden[which.max(boligsiden$pris), ]        # pris = 51 mio. kr.

# Hvor mange meget dyre boliger trækker gennemsnittet op?
sum(boligsiden$pris > 20000000, na.rm = TRUE)

### 2.1h Hvordan er kvmpris beregnet? ----
# Hvis kvmpris = pris / størrelse, er de to matematisk afhængige.
# Vi sammenligner vores egen beregning med kolonnen kvmpris.
egen_kvmpris <- boligsiden$pris / boligsiden$størrelse
summary(egen_kvmpris - boligsiden$kvmpris)   # 0 = præcis samme beregning
mean(abs(egen_kvmpris - boligsiden$kvmpris) < 100, na.rm = TRUE)  # andel der passer
# Andelen viser, hvor ofte forskellen er under 100 kr. pr. m2.
# En mulig forklaring på afvigelser er brug af vægtet areal.
# Det præcise beregningsgrundlag skal verificeres hos datakilden.


## 2.2 - Korrelation ----
### 2.2a Korrelation mellem størrelse og pris ----
# use = "complete.obs": kun rækker, hvor begge variable har værdier.
cor(boligsiden$størrelse, boligsiden$pris, use = "complete.obs")

### 2.2b Punktplot ----
ggplot(boligsiden, aes(x = størrelse, y = pris / 1000000)) +
  # na.rm = TRUE: de 5 boliger uden størrelse/pris udelades uden advarsel.
  geom_point(alpha = 0.3, colour = "#12263F", na.rm = TRUE) +
  labs(x = "Boligareal (m2)",
       y = "Pris (mio. kr.)",
       title    = "Størrelse og pris for boliger til salg",
       subtitle = "Svag positiv sammenhæng (r = 0,29)",
       caption  = "Kilde: boligsiden.dk (scrapede data)") +
  tema_faelles


## 2.3 - Simple regressioner ----
### 2.3a De fem modeller ----
# y = kvmpris i alle modeller. Kun x-variablen skifter.
# Model 4 bruger alder i stedet for byggeår: samme R2, lettere fortolkning.
model1 <- lm(kvmpris ~ størrelse, data = boligsiden)
model2 <- lm(kvmpris ~ grund,     data = boligsiden)
model3 <- lm(kvmpris ~ værelser,  data = boligsiden)
model4 <- lm(kvmpris ~ alder,     data = boligsiden)
model5 <- lm(kvmpris ~ mdudg,     data = boligsiden)

### 2.3b Fuldt output for hver model ----
summary(model1)
summary(model2)
summary(model3)
summary(model4)
summary(model5)

### 2.3c Samlet oversigt i én tabel ----
modeller <- list(størrelse = model1, grund = model2, værelser = model3,
                 alder = model4, mdudg = model5)

oversigt <- data.frame(
  x_variabel = names(modeller),
  estimate   = sapply(modeller, function(m) coef(m)[2]),
  p_vaerdi   = sapply(modeller, function(m) summary(m)$coefficients[2, 4]),
  r2         = sapply(modeller, function(m) summary(m)$r.squared),
  n          = sapply(modeller, nobs)     # antal observationer
)
oversigt$estimate <- round(oversigt$estimate, 3)
oversigt$r2       <- round(oversigt$r2, 4)
# Meget små p-værdier vises som "< 2e-16" i stedet for 0.
oversigt$p_vaerdi <- format.pval(oversigt$p_vaerdi, digits = 3)
rownames(oversigt) <- NULL   # fjerner dobbelte rækkenavne som "mdudg.mdudg"
oversigt
# Alle fem er signifikante, men kun mdudg forklarer meget af variationen.
# I et stort datasæt bliver selv små sammenhænge signifikante.

### 2.3d Korrelationsmatrix ----
cor(boligsiden[, c("kvmpris","størrelse","grund","værelser","alder","mdudg")],
    use = "complete.obs")

### 2.3e Model 6: ligger boligen i en storby? ----
# Feedbacken foreslog at gruppere postnumre geografisk i stedet for at
# bruge postnr direkte. Vi laver en simpel version: postnumrene i de fire
# største byer (København, Aarhus, Odense, Aalborg) mod resten af landet.
# Inddelingen er grov - fx tæller 2xxx-forstæder med som København.
pn <- as.numeric(as.character(boligsiden$postnr))

er_storby <- (pn >= 1000 & pn <= 2999) |   # København og omegn
  (pn >= 8000 & pn <= 8270) |   # Aarhus
  (pn >= 5000 & pn <= 5270) |   # Odense
  (pn >= 9000 & pn <= 9220)     # Aalborg

# NA bevares for de 173 boliger uden adresse.
boligsiden$storby <- factor(ifelse(er_storby, "storby", "resten"),
                            levels = c("resten", "storby"))

table(boligsiden$storby, useNA = "ifany")

# Median kvmpris i de to grupper
tapply(boligsiden$kvmpris, boligsiden$storby, median, na.rm = TRUE)

# x er her en kategori (0/1). Estimate er derfor forskellen i
# gennemsnitlig kvmpris mellem storby og resten af landet.
model6 <- lm(kvmpris ~ storby, data = boligsiden)
summary(model6)
nobs(model6)   # færre end 2547, fordi boliger uden postnr udelades

# Boksplot af kvmpris i de to grupper.
# Medianen skrives over hver boks, så tallet kan aflæses direkte.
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
  # Lysere blå, så medianlinjen kan ses i boksen
  scale_fill_manual(values = c("resten" = "#7A93B3", "storby" = "#C9963F")) +
  scale_x_discrete(labels = c("resten" = "Resten af landet",
                              "storby" = "Valgte storbyområder")) +
  labs(x = NULL,
       y = "Kvadratmeterpris (1.000 kr.)",
       title    = "Kvadratmeterpris i storby og resten af landet",
       subtitle = "Medianen er ca. tre gange højere i de valgte storbyområder",
       caption  = "Kilde: boligsiden.dk (scrapede data)") +
  tema_faelles

### 2.3f Supplerende analyse: multipel regression (model 7) ----
# De simple modeller ser kun på én x-variabel ad gangen. Her undersøger vi,
# om sammenhængen med storby består, når vi samtidig tager højde for
# boligens størrelse, grund, antal værelser og alder.
# mdudg er udeladt, fordi den sandsynligvis selv afhænger af boligens værdi.
model7 <- lm(kvmpris ~ storby + størrelse + grund + værelser + alder,
             data = boligsiden)
summary(model7)
nobs(model7)    # samme 2.376 boliger som model 6


## 2.4 - Korrelation og regression ----
# I simpel lineær regression med intercept er R2 lig korrelationen i anden.
r_mdudg <- cor(boligsiden$mdudg, boligsiden$kvmpris, use = "complete.obs")

r_mdudg                      # korrelationen
r_mdudg^2                    # korrelationen i anden
summary(model5)$r.squared    # modellens R2 - samme tal
