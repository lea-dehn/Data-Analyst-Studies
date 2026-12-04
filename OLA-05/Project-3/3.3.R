# Opgave 3.3 - Illustration af forklarende variabel

# 1. Gruppering af svarkategorier
gruppe <- as.character(clm_data$Laanemuligheder)

gruppe[gruppe == "Meget dårlige"] <- "Dårlige"
gruppe[gruppe == "Meget gode"] <- "Gode"

gruppe <- factor(gruppe,
                 levels = c("Dårlige", "Neutrale", "Gode"))

# Kontroller antal og procentfordeling
antal <- table(gruppe)
procent <- prop.table(antal) * 100

antal
round(procent, 1)

# 2. Beregn gennemsnitlig logaritmetransformeret balancesum
gennemsnit <- tapply(clm_data$Log_balance,
                     gruppe, mean)

round(gennemsnit, 2)

# 3. Grafisk illustration

par(mar = c(10, 5, 5, 2))

soejler <- barplot(
  gennemsnit,
  main = "Virksomheder med større balancesum\nvurderer deres lånemuligheder bedre",
  ylab = "Gennemsnitlig ln(Balancesum i 1.000 kr.)",
  col = "steelblue",
  ylim = c(0, 14)
)

# Tilføj forklarende værdier over søjlerne
text(
  soejler, gennemsnit,
  labels = paste0(
    "Gns. = ", round(gennemsnit, 2), "\n",
    "Antal = ", antal, "\n",
    "Andel = ", round(procent, 1), " %"
  ),
  pos = 3,
  cex = 0.8
)

# Tilføj titel på x-aksen
mtext("Vurdering af lånemuligheder",
      side = 1, line = 3)

# Tilføj datakilde
mtext(
  "Datakilde: regnskaber_industri_transport_byg_5_25000_ansatte_anonym",
  side = 1, line = 5, adj = 0, cex = 0.65
)

# Tilføj metodisk inspiration
mtext(
  "Inspiration: Dansk Industri (2016),",
  side = 1, line = 6, adj = 0, cex = 0.7
)

mtext(
  "Gode muligheder for at låne penge i hele landet, s. 6.",
  side = 1, line = 7, adj = 0, cex = 0.7
)

# Tilføj regnskabsår og antal observationer
mtext(
  "Egne beregninger. Regnskabsår 2020. N = 4.423.",
  side = 1, line = 8, adj = 0, cex = 0.7
)

par(mar = c(5, 4, 4, 2))
