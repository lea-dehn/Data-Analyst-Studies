#Opgave 1.2 Kategori-variabel

dfBy <- dfBy %>%
  mutate(
    bycat = case_when(
      value < 1000 ~ "landsby",
      value < 5000 ~ "lille by",
      value < 20000 ~ "almindelig by",
      value < 100000 ~ "større by",
      value >= 100000 ~ "storby"
    )
  )

#tabel der fordeler postområder på bykategori og indbyggertal

bycat_tabel <- dfBy %>%
  mutate(
    Område = sub("^\\S+\\s+", "", PNR20),
    Område = sub("\\s*\\(.*\\)$", "", Område),
    
    Bykategori = factor(
      bycat,
      levels = c(
        "landsby",
        "lille by",
        "almindelig by",
        "større by",
        "storby"
      )
    )
  ) %>%
  group_by(Bykategori) %>%
  arrange(desc(value), .by_group = TRUE) %>%
  slice_head(n = 3) %>%
  ungroup() %>%
  select(Område, value, Bykategori) %>%
  rename(
    Indbyggertal = value
  )

#Opgave 1.3 Merge de to dataframes

bolig <- read.csv("boligsiden.csv")

#vælg de variable fra DST, der skal bruges i merge

dfBy_merge <- dfBy %>%
  select(postnr, bycat)

#sørg for at postnummer har samme datatype

bolig <- bolig %>%
  mutate(
    postnr = as.numeric(postnr)
  )

#merge via postnummer
