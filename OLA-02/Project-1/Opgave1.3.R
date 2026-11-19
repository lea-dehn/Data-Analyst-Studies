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