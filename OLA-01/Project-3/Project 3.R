terning <- (1:6)
terning
kast <- sample(terning, 25000, replace=TRUE)
kast
antalfemmer <- sum(kast==5)
antalfemmer
total_rolls <- 2500
number_of_5s <- 4187
print(antalfemmer/2500*100)

#3.2
terning2 <- (1:6)
terning2
kast2 <-  function(){
  kast <- sample(terning2,6,replace=TRUE)
  sum(kast)
}
kast2()

resultater <-  replicate(10000,kast2())
resultater
barplot(table(resultater))
