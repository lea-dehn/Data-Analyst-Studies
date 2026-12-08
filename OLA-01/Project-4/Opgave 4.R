# Opgave 4 - Dataframes ----

## 4.1 - Månedlige observationer ----

### 4.1a Kolonnerne ----
# each = 9: hvert bogstav ni gange (AAAAAAAAA BBBBBBBBB ...).
# times = 4: hele talrækken fire gange (1-9, 1-9, ...).
Klasse <- rep(c("A","B","C","D"), each = 9)
Uge    <- rep(seq(1, 9), times = 4)

Score <- c(22,23,24,24,22,25,20,21,25,
           26,27,28,25,26,27,26,25,28,
           20,21,18,19,21,20,21,17,16,
           30,32,31,29,32,28,30,31,32)

### 4.1b Saml til dataframe ----
data <- data.frame(Klasse, Uge, Score)

dim(data)        # 36 rækker, 3 kolonner
head(data, 20)


## 4.2 - Kvartalsvise observationer ----
### 4.2a Tom dataframe ----
# rbind() skal have noget at tilføje rækker til.
data2 <- data.frame(
  Klasse = character(),
  Uge    = numeric(),
  Score  = numeric()
)

### 4.2b Loopet ----
# Loopet kører ALLE 36 rækker, men i %% 3 == 0 er kun sand hver
# tredje gang. Derfor får vi 12 rækker ud.
# (Tilføj print(i) i loopet for selv at se, at det kører 36 gange.)
for (i in 1:nrow(data)) {
  if (i %% 3 == 0) {
    ny_raekke <- data.frame(
      Klasse = data$Klasse[i],
      Uge    = data$Uge[i],
      # Gennemsnit for uge 1-3, 4-6 og 7-9 - ikke et rullende gennemsnit.
      Score  = mean(data$Score[(i-2):i])
    )
    data2 <- rbind(data2, ny_raekke)
  }
}

### 4.2c Resultat ----
data2
dim(data2)       # 12 rækker: fire klasser gange tre perioder


## 4.3 - Pivot ----
# pivot_wider gør klasserne til hver sin kolonne - fra langt til bredt
# format. Resultatet får kolonnerne Uge, A, B, C, D.
data3 <- pivot_wider(data2,
                     names_from  = Klasse,
                     values_from = Score)
data3


# Ekstra kontrol: ugyldige postnumre ----
# Tre boliger har postnr 0 eller 1, mens kolonnen by indeholder tal,
# der ligner postnumre. Værdierne ser ud til at stå i den forkerte kolonne.
pn <- as.numeric(as.character(boligsiden$postnr))
boligsiden[which(pn < 1000), c("vej", "vejnr", "postnr", "by")]

# Afhænger resultatet af de tre boliger? Vi kører model 6 og 7 uden dem.
# behold = alle rækker undtagen dem med postnr under 1000.
# Det er kun en kontrol af postnr 0 og 1, ikke af alle postnumre.
behold <- is.na(pn) | pn >= 1000

model6_kontrol <- lm(kvmpris ~ storby, data = boligsiden[behold, ])
model7_kontrol <- lm(kvmpris ~ storby + størrelse + grund + værelser + alder,
                     data = boligsiden[behold, ])

coef(model6_kontrol)["storbystorby"]   # ca. 25.202 mod 25.207 i model 6
coef(model7_kontrol)["storbystorby"]   # ca. 24.889 mod 24.895 i model 7
nobs(model6_kontrol)                   # 2.373 mod 2.376
