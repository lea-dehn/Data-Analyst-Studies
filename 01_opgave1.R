# 1.1 KOMBINATIONSALGORITME I R 

# TRIN 1: Hent forbrugertilliden (FORV1)

forv1_meta <- dst_meta(table = "FORV1", lang = "da")

# Alle spørgsmål undtagen F1 (selve indikatoren) og F11 (mangler data efter 2025)
spoergsmaal <- forv1_meta$values$INDIKATOR$text
spoergsmaal <- spoergsmaal[
  !grepl("Forbrugertillidsindikatoren|Anser det som fornuftigt", spoergsmaal)
]
spoergsmaal   # tjek: 11 spørgsmål

forv1 <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = spoergsmaal, Tid = "*"),
  meta_data = forv1_meta,
  lang = "da",
  parse_dst_tid = FALSE
)

# Behold januar 2000 og frem
forv1 <- forv1[forv1$TID >= "2000M01", ]

# Ét spørgsmål pr. kolonne, én måned pr. række
forv1 <- pivot_wider(forv1, id_cols = TID, names_from = INDIKATOR, values_from = value)
forv1 <- as.data.frame(forv1)
forv1 <- forv1[order(forv1$TID), ]
rownames(forv1) <- NULL


# TRIN 2: Fra måneder til kvartaler (gennemsnit af tre måneder)

maaned  <- as.numeric(substr(forv1$TID, 6, 7))
kvartal <- paste0(substr(forv1$TID, 1, 4), "K", ceiling(maaned / 3))

forv1_kvt <- aggregate(forv1[, -1], by = list(TID = kvartal), FUN = mean)

# Krydstjek: første spørgsmål i 2000K1 = gennemsnittet af jan., feb. og mar. 2000
mean(forv1[1:3, 2])
forv1_kvt[1, 2]

dim(forv1_kvt)     # kvartaler x 12 (TID + 11 spørgsmål)
names(forv1_kvt)   # rækkefølge: F2, F3, F4, F5, F9, F6, F7, F8, F10, F12, F13


# TRIN 3: Vend F6 (priser i dag) og F8 (arbejdsløshed)
# For begge betyder et højt tal noget dårligt for forbruget, og de er
# negativt korreleret med forbruget (se trin 9). Jonsson og Lindén (2009,
# tabel 1, note a) gør det samme. F7 (priser om et år) er positiv og vendes IKKE.

vend <- grepl("^F6 |^F8 ", names(forv1_kvt))
names(forv1_kvt)[vend]   # tjek: priser i dag og arbejdsløshed

# OBS: kør kun denne linje ÉN gang. Ellers vender fortegnet tilbage.
forv1_kvt[, vend] <- -forv1_kvt[, vend]

# Spørgsmålenes navne, lange og korte (F2, F3, ...)
spg_navne  <- names(forv1_kvt)[-1]
kort_navne <- sub(" .*", "", spg_navne)

# Mikrospørgsmål = husholdningens egen økonomi og egne køb (resten er makro)
mikro <- c("F2", "F3", "F9", "F10", "F12", "F13")

# Hjælpefunktion: "3-5-7-9-10" bliver til "F4, F7, F9, F10, F12"
# (tallene er spørgsmålenes placering i tabellen)
navn_paa <- function(k) {
  nr <- as.numeric(strsplit(k, "-")[[1]])
  paste(kort_navne[nr], collapse = ", ")
}


# TRIN 4: Test uden loop (første kvartal, alle kombinationer af 3 spørgsmål)

x <- colMeans(matrix(as.numeric(combn(forv1_kvt[1, -1], 3)), nrow = 3))

# Krydstjek: første kombination = gennemsnittet af spørgsmål 1, 2 og 3
x[1]
mean(as.numeric(forv1_kvt[1, 2:4]))


# TRIN 5: Loop – alle kombinationer for alle kvartaler

antal_spg <- ncol(forv1_kvt) - 1   # 11, tælles fra data

combi_liste <- list()              # ét "hul" pr. antal spørgsmål (1 til 11)
navne <- NULL

for (k in 1:antal_spg) {
  
  # Tom matrix: kvartaler i rækker, kombinationer i kolonner
  z <- matrix(0, nrow = nrow(forv1_kvt), ncol = choose(antal_spg, k))
  
  # Ét kvartal ad gangen
  for (i in 1:nrow(forv1_kvt)) {
    z[i, ] <- colMeans(matrix(as.numeric(combn(forv1_kvt[i, -1], k)), nrow = k))
  }
  
  combi_liste[[k]] <- z                                            # læg i hul nr. k
  navne <- c(navne, combn(1:antal_spg, k, paste, collapse = "-"))  # fx "1-2-5"
}

# Sæt alle hullerne sammen ved siden af hinanden
indikatorer <- do.call(cbind, combi_liste)
colnames(indikatorer) <- navne
rownames(indikatorer) <- forv1_kvt$TID

# Krydstjek
dim(indikatorer)                                 # kvartaler x 2047
stopifnot(ncol(indikatorer) == 2^antal_spg - 1)
sum(is.na(indikatorer))                          # skal være 0
indikatorer[1, "1-2-3"]; x[1]                    # skal være ens


# FIGUR 1 (rapport): de første fem kvartaler med korte navne
figur1 <- forv1_kvt[, -1]
names(figur1)    <- kort_navne
rownames(figur1) <- forv1_kvt$TID
head(round(figur1, 1), 5)

# FIGUR 2 (rapport): eksempler på kombinationer
round(indikatorer[1:5, c("1", "1-2", "1-2-3", "1-2-3-4-5")], 2)
