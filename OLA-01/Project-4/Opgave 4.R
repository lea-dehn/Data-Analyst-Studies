# Opgave 4.1 - Månedlige observationer
## 4.1a Kolonnerne ----
# each = 9: hvert bogstav ni gange (AAAAAAAAA BBBBBBBBB ...).
# times = 4: hele talrækken fire gange (1-9, 1-9, ...).
Klasse <- rep(c("A","B","C","D"), each = 9)
Uge    <- rep(seq(1, 9), times = 4)

Score <- c(22,23,24,24,22,25,20,21,25,
           26,27,28,25,26,27,26,25,28,
           20,21,18,19,21,20,21,17,16,
           30,32,31,29,32,28,30,31,32)

## 4.1b Saml til dataframe ----
data <- data.frame(Klasse, Uge, Score)

dim(data)        # 36 rækker, 3 kolonner
head(data, 20)


# Opgave 4.2 - Kvartalsvise observationer 
## 4.2a Tom dataframe ----
# rbind() skal have noget at tilføje rækker til.
data2 <- data.frame(
  Klasse = character(),
  Uge    = numeric(),
  Score  = numeric()
)

## 4.2b Loopet ----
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

## 4.2c Resultat ----
data2
dim(data2)       # 12 ræ
# =====================================================
# OPGAVE 4 - DATAFRAMES
# =====================================================

# Pakken tidyr bruges til pivot_wider() i opgave 4.3
# Installer kun pakken første gang:
# install.packages("tidyr")

library(tidyr)


# OPGAVE 4.1 - MÅNEDLIGE OBSERVATIONER ----------------

# Hvert bogstav gentages 9 gange
Klasse <- rep(c("A", "B", "C", "D"), each = 9)

# Tallene 1 til 9 gentages for hver klasse
Uge <- rep(seq(1, 9), times = 4)

# Vi vælger 36 observationer - 9 til hver klasse
Score <- c(
  22, 23, 24, 24, 22, 25, 20, 21, 25,
  26, 27, 28, 25, 26, 27, 26, 25, 28,
  20, 21, 18, 19, 21, 20, 21, 17, 16,
  30, 32, 31, 29, 32, 28, 30, 31, 32
)

# Saml de tre vektorer i en dataframe
data <- data.frame(Klasse, Uge, Score)

# Kontroller størrelse og indhold
dim(data)
print(data)


# OPGAVE 4.2 - KVARTALSVISE OBSERVATIONER ------------

# Opret en tom dataframe med samme kolonnenavne
data2 <- data.frame(
  Klasse = character(),
  Uge = numeric(),
  Score = numeric()
)

# Loopet gennemgår alle 36 rækker
for (i in 1:nrow(data)) {
  
  # Betingelsen er kun sand ved hver tredje række
  if (i %% 3 == 0) {
    
    # Opret en række med klassens navn, uge og gennemsnit
    ny_raekke <- data.frame(
      Klasse = data$Klasse[i],
      Uge = data$Uge[i],
      Score = mean(data$Score[(i-2):i])
    )
    
    # Tilføj den nye række til data2
    data2 <- rbind(data2, ny_raekke)
  }
}

# Vis resultatet
print(data2)
dim(data2)


# OPGAVE 4.3 - PIVOT -------------------------------

# Gør klasserne A, B, C og D til hver sin kolonne
data3 <- pivot_wider(
  data2,
  names_from = Klasse,
  values_from = Score
)

# Vis resultatet
print(data3)
dim(data3)



# Opgave 4.3 - Pivot 
# pivot_wider gør klasserne til hver sin kolonne - fra langt til bredt
# format. Resultatet får kolonnerne Uge, A, B, C, D.
data3 <- pivot_wider(data2,
                     names_from  = Klasse,
                     values_from = Score)
data3
