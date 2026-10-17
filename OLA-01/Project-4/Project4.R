# We are tracking the score of four school classes every week for nine weeks
#make rows
rep("A", 9) 
Klasse <- c(
  rep("A", 9),
  rep("B", 9),
  rep("C", 9),
  rep("D", 9)
)
klasse

Uge <- rep(seq(1, 9), 4)
uge

Score <- c(5, 7, 6, 8, 4, 7, 9, 6, 8,
           6, 5, 7, 8, 7, 6, 9, 8, 5,
           4, 6, 5, 7, 8, 6, 7, 9, 8,
           7, 8, 6, 5, 9, 7, 8, 6, 9)

Score

klasse_df <- data.frame(Klasse, Uge, Score)
klasse_df


# Jeg laver en tom dataframe, hvor de nye resultater skal gemmes
klasse_df_ny <- data.frame(
  Klasse = character(),
  Uge = numeric(),
  Score = numeric()
)

# Jeg går igennem observationerne fra 1 til 27 én ad gangen
# i fortæller, hvilket rækkenummer loopet er nået til
for (i in 1:27) {
  
  # Jeg bruger modulo %% til at finde hver tredje observation
  # Hvis i kan deles med 3 uden rest, udfører R koden nedenunder
  if (i %% 3 == 0) {
    
    # Jeg laver en ny række
    ny_række <- data.frame(
      
      # Jeg tager værdien fra kolonnen Klasse ved række i
      Klasse = klasse_df$Klasse[i],
      
      # Jeg tager værdien fra kolonnen Uge ved række i
      Uge = klasse_df$Uge[i],
      
      # Jeg beregner gennemsnittet af den aktuelle score
      # og de to foregående scores
      # Hvis i = 6, bliver (i-2):i til 4:6
      Score = mean(klasse_df$Score[(i-2):i])
    )
    
    # Jeg tilføjer den nye række til min nye dataframe
    klasse_df_ny <- rbind(klasse_df_ny, ny_række)
  }
}

# Jeg viser den færdige dataframe
klasse_df_ny

library(tidyr)

# Jeg indlæser pakken tidyr,
# fordi pivot_wider() findes i denne pakke
library(tidyr)

# Jeg laver en ny dataframe i bredt format
klasse_df_wide <- pivot_wider(
  
  # Jeg bruger dataframen fra opgave 4.2
  klasse_df_ny,
  
  # Værdierne i kolonnen Klasse
  # skal blive til nye kolonnenavne
  # Derfor bliver A, B, C og D til egne kolonner
  names_from = Klasse,
  
  # Værdierne fra Score
  # skal placeres inde i de nye A, B, C og D kolonner
  values_from = Score
)

# Jeg viser den nye dataframe
klasse_df_wide
