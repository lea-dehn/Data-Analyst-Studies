# ============================================================
# OLA 5 - Opgave 3.2
# Cumulative Link Model (CLM)
# ============================================================


# 1. Forretningsforståelse ------------------------------------

# Formålet er at undersøge sammenhængen mellem
# virksomhedskarakteristika og vurderingen af lånemuligheder.

# Afhængig variabel:
# Virksomhedernes vurdering af lånemuligheder.

# Forklarende variable:
# Antal ansatte, afkastningsgrad, soliditetsgrad
# og likviditetsgrad.

# Regnskabstal fra 2020 anvendes på grund af høj datadækning.


# 2. Dataforståelse -------------------------------------------

# Udvælg relevante variable til modellen
clm_data <- data.frame(
  Laanemuligheder = svar,
  Antal_ansatte = data[["Antal ansatte Cvr-nr."]],
  Afkastningsgrad = data[["Afkastningsgrad 2020 (%)"]],
  Soliditetsgrad = data[["Soliditetsgrad 2020 (%)"]],
  Likviditetsgrad = data[["Likviditetsgrad 2020 (%)"]]
)

# Undersøg datasættet
View(clm_data)
dim(clm_data)
str(clm_data)
summary(clm_data)

# Undersøg manglende værdier
colSums(is.na(clm_data))


# 3. Dataklargøring -------------------------------------------

# 3.1 Frasortering af "Ved ikke"

# Fjern svar uden en naturlig placering på ordinalskalaen
clm_data <- subset(clm_data,
                   Laanemuligheder != "Ved ikke")

# Kontroller antal observationer efter frasortering
nrow(clm_data)


# 3.2 Definition af ordinal afhængig variabel

clm_data$Laanemuligheder <- ordered(
  clm_data$Laanemuligheder,
  levels = c("Meget dårlige",
             "Dårlige",
             "Neutrale",
             "Gode",
             "Meget gode")
)

# Kontroller rækkefølgen og variablens datatype
levels(clm_data$Laanemuligheder)
is.ordered(clm_data$Laanemuligheder)


# 3.3 Håndtering af manglende værdier

# Undersøg antal observationer med manglende værdier
sum(!complete.cases(clm_data))

# Fjern observationer med manglende værdier
clm_data <- na.omit(clm_data)

# Kontroller det endelige analysedatasæt
dim(clm_data)
colSums(is.na(clm_data))
table(clm_data$Laanemuligheder)


# 3.4 Standardisering af forklarende variable

# Standardisering anvendes for at reducere numeriske
# problemer som følge af forskellige måleskalaer.

# Opret en kopi af analysedatasættet
clm_data_std <- clm_data

# Standardiser de forklarende variable
clm_data_std$Antal_ansatte <-
  as.numeric(scale(clm_data$Antal_ansatte))

clm_data_std$Afkastningsgrad <-
  as.numeric(scale(clm_data$Afkastningsgrad))

clm_data_std$Soliditetsgrad <-
  as.numeric(scale(clm_data$Soliditetsgrad))

clm_data_std$Likviditetsgrad <-
  as.numeric(scale(clm_data$Likviditetsgrad))

# Kontroller middelværdier og standardafvigelser
round(colMeans(clm_data_std[, 2:5]), 4)
apply(clm_data_std[, 2:5], 2, sd)


# 4. Eksplorativ dataanalyse -----------------------------------

# 4.1 Fordeling af forklarende variable

# Vis fire histogrammer samlet
par(mfrow = c(2, 2), mar = c(5, 4, 3, 2))

hist(clm_data$Antal_ansatte,
     main = "Fordeling af antal ansatte",
     xlab = "Antal ansatte",
     ylab = "Hyppighed",
     col = "steelblue")

hist(clm_data$Afkastningsgrad,
     main = "Fordeling af afkastningsgrad",
     xlab = "Afkastningsgrad (%)",
     ylab = "Hyppighed",
     col = "steelblue")

hist(clm_data$Soliditetsgrad,
     main = "Fordeling af soliditetsgrad",
     xlab = "Soliditetsgrad (%)",
     ylab = "Hyppighed",
     col = "steelblue")

hist(clm_data$Likviditetsgrad,
     main = "Fordeling af likviditetsgrad",
     xlab = "Likviditetsgrad (%)",
     ylab = "Hyppighed",
     col = "steelblue")

# Tilføj fælles kildeangivelse
mtext("Kilde: Opgavens datasæt. Egne beregninger. N = 4.423",
      side = 1,
      line = 3.5,
      cex = 0.7)

# Nulstil figurindstillinger
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))


# 4.2 Korrelationsanalyse

# Beregn korrelation mellem de forklarende variable
korrelation <- cor(clm_data[, 2:5])

# Vis korrelationsmatrix med to decimaler
round(korrelation, 2)


# 5. Modellering ----------------------------------------------

# Installer pakken ordinal, hvis den ikke er installeret
# install.packages("ordinal")

# Indlæs pakken
library(ordinal)


# 5.1 CLM uden standardisering

model1 <- clm(
  Laanemuligheder ~ Antal_ansatte +
    Afkastningsgrad +
    Soliditetsgrad +
    Likviditetsgrad,
  data = clm_data,
  link = "logit"
)

# Vis modellens resultater
summary(model1)


# 5.2 CLM med standardisering

model2 <- clm(
  Laanemuligheder ~ Antal_ansatte +
    Afkastningsgrad +
    Soliditetsgrad +
    Likviditetsgrad,
  data = clm_data_std,
  link = "logit"
)

# Vis modellens resultater
summary(model2)


# 6. Evaluering -----------------------------------------------

# 6.1 Sammenligning af modellernes AIC
AIC(model1, model2)

# 6.2 Kontrol af antal observationer
nobs(model1)
nobs(model2)

# Find variable vedrørende aktiver og balancesum
grep("aktiv|balance",
     names(data),
     value = TRUE,
     ignore.case = TRUE)

# Undersøg balancesummen for 2020
summary(data[["Balance 2020 (1.000 kr)"]])

# Kontroller variablens datatype
class(data[["Balance 2020 (1.000 kr)"]])

# Undersøg antal manglende værdier
sum(is.na(data[["Balance 2020 (1.000 kr)"]]))

# Kontroller sammenhængen mellem aktiver og balancesum
difference <- data[["Balance 2020 (1.000 kr)"]] -
  (data[["Anlægsaktiver 2020 (1.000 kr)"]] +
     data[["Omsætningsaktiver 2020 (1.000 kr)"]])

summary(difference)

# Kontroller forskellen mellem aktiver og balancesum
summary(difference)

# Kontroller antal afvigelser
sum(abs(difference) > 1, na.rm = TRUE)

# Kontroller manglende værdier i sammenligningen
sum(is.na(difference))

# Fordeling af balancesum
hist(data[["Balance 2020 (1.000 kr)"]],
     main = "Fordeling af balancesum 2020",
     xlab = "Balancesum (1.000 kr.)",
     ylab = "Hyppighed",
     col = "steelblue",
     breaks = 30)

# Fordeling af logaritmetransformeret balancesum
hist(log(data[["Balance 2020 (1.000 kr)"]]),
     main = "Fordeling af logaritmetransformeret balancesum",
     xlab = "Logaritmen af balancesummen",
     ylab = "Hyppighed",
     col = "steelblue",
     breaks = 30)


# Udvælg balancesum og fjern manglende værdier
balance <- na.omit(data[["Balance 2020 (1.000 kr)"]])

# Beregn fordelingen
h <- hist(balance, breaks = 30, plot = FALSE)
h$counts <- h$counts / length(balance) * 100

# Grafisk illustration
par(mar = c(8, 4, 4, 2))

plot(h,
     freq = TRUE,
     main = "Fordeling af virksomhedernes balancesum i 2020",
     xlab = "Balancesum (1.000 kr.)",
     ylab = "Andel i procent",
     col = "steelblue",
     border = "white")

# Kilde og antal observationer
mtext("Kilde: regnskaber_industri_transport_byg_5_25000_ansatte_anonym",
      side = 1, line = 5, adj = 0, cex = 0.7)

mtext(paste("Egne beregninger. N =", length(balance)),
      side = 1, line = 6, adj = 0, cex = 0.7)

# Logaritmetransformation af balancesummen
log_balance <- log(balance)

# Beregn fordelingen
h_log <- hist(log_balance, breaks = 30, plot = FALSE)
h_log$counts <- h_log$counts / length(log_balance) * 100

# Grafisk illustration
par(mar = c(8, 4, 4, 2))

plot(h_log,
     freq = TRUE,
     main = "Fordeling af logaritmetransformeret balancesum i 2020",
     xlab = "Logaritmen af balancesummen",
     ylab = "Andel i procent",
     col = "steelblue",
     border = "white")

# Kilde og antal observationer
mtext("Kilde: regnskaber_industri_transport_byg_5_25000_ansatte_anonym",
      side = 1, line = 5, adj = 0, cex = 0.7)

mtext(paste("Egne beregninger. N =", length(log_balance)),
      side = 1, line = 6, adj = 0, cex = 0.7)

# Nulstil grafiske indstillinger
par(mar = c(5, 4, 4, 2))
