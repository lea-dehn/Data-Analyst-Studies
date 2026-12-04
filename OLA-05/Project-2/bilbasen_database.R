# ============================================================
# OLA 5 - Opgave 2.1
# Lagring af data i MySQL
# ============================================================

# 1. Indlæs indsamlede data ----------------------------------

data <- readRDS("/home/ubuntu/ola5/bilbasen_data.rds")


# 2. Datavalidering ------------------------------------------

stopifnot(
  nrow(data) > 0,
  !anyNA(data),
  !anyDuplicated(data$carid),
  all(data$price > 0),
  all(data$carid > 0),
  all(nchar(data$link) <= 200),
  all(grepl("^https://www\\.bilbasen\\.dk/[a-zA-Z0-9/-]+$",
            data$link)),
  all(c(2022, 2024) %in% data$search_year)
)


# 3. Forbered SQL --------------------------------------------

# Indsæt nye biler uden at overskrive eksisterende oplysninger

sql_bil <- paste0(
  "INSERT INTO bil (carid, link, make_model) VALUES (",
  data$carid, ", '",
  data$link, "', 'VW ID.4') ",
  "ON DUPLICATE KEY UPDATE carid = carid;"
)

# Gem priser og indsamlingstidspunkt

sql_pris <- paste0(
  "INSERT INTO pris ",
  "(carid, scrapedate, price, collected_at) VALUES (",
  data$carid, ", '",
  data$scrapedate, "', ",
  data$price, ", '",
  data$collected_at, "');"
)


# 4. Gem data i MySQL ----------------------------------------

# Transaktion sikrer samlet lagring

sql <- c(
  "START TRANSACTION;",
  sql_bil,
  sql_pris,
  "COMMIT;"
)

sql_fil <- tempfile(fileext = ".sql")

writeLines(sql, sql_fil)

status <- system2(
  "/usr/bin/mysql",
  c("-u", "ubuntu", "-D", "bilbasen"),
  stdin = sql_fil
)

unlink(sql_fil)

if (status != 0) {
  stop("Fejl ved lagring i MySQL.")
}

cat("Antal gemte prisobservationer:", nrow(data), "\n")
cat("Indsamlingstidspunkt:", unique(data$collected_at), "UTC\n")
cat("Lagring gennemført.\n")
