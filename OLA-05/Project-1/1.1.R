
# OLA 5 - Opgave 1.1
# IoT og Retail - Threshold Customer Counting
# CRISP-DM


# 1. Forretningsforståelse ---------------------------------

# Formålet er at undersøge, hvordan en afstandssensor
# (HC-SR04) kan anvendes til registrering af personaktivitet
# i en retail-butik.

# Der er gennemført tre forsøg på Nørrebro Campus:
# Test 1: Frem og tilbage
# Test 2: Hurtigt frem og tilbage
# Test 3: Side om side og kryds


# 2. Dataforståelse ---------------------------------------

library(jsonlite)

# Indlæs data hentet fra REST API på AWS
data <- fromJSON("measurements.json")

# Undersøg datasættet
dim(data)
str(data)
head(data)
summary(data)

# Kontrollér antal observationer pr. test
table(data$test_id)

# Kontrollér manglende værdier
colSums(is.na(data))

# Kontrollér dubletter
sum(duplicated(data))

# Kontrollér afstandsmålinger i centimeter
summary(data$distance_cm)

# Kontrollér datasættets struktur
stopifnot(
  nrow(data) == 646,
  is.numeric(data$distance_cm),
  all(data$test_id %in% 1:3)
)


# 3. Dataforberedelse -------------------------------------

# Sammenlæg dato og tid
timestamp <- as.POSIXct(
  paste(data$date, data$time),
  format = "%Y-%m-%d %H:%M:%OS",
  tz = "Europe/Copenhagen"
)

# Klargør datasæt til MySQL
db_data <- data.frame(
  timestamp = paste(data$date, data$time),
  location = "Nørrebro Campus",
  distance_cm = data$distance_cm,
  measured_at = round(as.numeric(timestamp) * 1000),
  test_id = data$test_id
)

# Kontrollér det klargjorte datasæt
dim(db_data)
str(db_data)
head(db_data)
colSums(is.na(db_data))

# Kontrollér tidsperiode
range(db_data$timestamp)

# Kontrollér antal observationer pr. test
table(db_data$test_id)

# Kontrollér dubletter
sum(duplicated(db_data))

# Kontrollér Unix-tidsstempler
sprintf("%.0f", head(db_data$measured_at))

# Kontrollér konvertering af tidsstempler
stopifnot(!anyNA(timestamp))

# Gem det klargjorte datasæt lokalt
saveRDS(db_data, "db_data.rds")


# 4. Modellering ------------------------------------------

# Udvikling af Threshold Customer Counting-algoritme


# 5. Evaluering -------------------------------------------

# Sammenligning af registreret og faktisk personaktivitet


# 6. Implementering ---------------------------------------

# Lagring af sensordata i MySQL på AWS
# Udtræk af sensordata fra MySQL

# Klargør afstandsmålinger til SQL
afstand <- ifelse(
  is.na(db_data$distance_cm),
  "NULL",
  as.character(db_data$distance_cm)
)

# Generér SQL-kommandoer
sql <- sprintf(
  paste0(
    "INSERT INTO measurements ",
    "(timestamp, location, distance_cm, measured_at, test_id) ",
    "VALUES ('%s', '%s', %s, %.0f, %d);"
  ),
  db_data$timestamp,
  db_data$location,
  afstand,
  db_data$measured_at,
  db_data$test_id
)

# Gem SQL-fil
writeLines(
  c("START TRANSACTION;", sql, "COMMIT;"),
  "measurements.sql"
)

# Kontrollér SQL-filen
file.exists("measurements.sql")
length(sql)
