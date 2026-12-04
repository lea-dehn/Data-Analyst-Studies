# Opgave 2.2 - Load the first scraping results

# Read the saved data files
forhandler <- readRDS("forhandler.rds")
bil <- readRDS("bil.rds")
pris <- readRDS("pris.rds")

# Convert IDs to integers to match the SQL database
forhandler$dealer_id <- as.integer(forhandler$dealer_id)
bil$carid <- as.integer(bil$carid)
bil$dealer_id <- as.integer(bil$dealer_id)
pris$carid <- as.integer(pris$carid)

# Check the number of rows before importing
nrow(forhandler)
nrow(bil)
nrow(pris)

# Insert dealers first (because cars reference dealers)
dbWriteTable(con, "forhandler", forhandler, append = TRUE)

# Insert cars
dbWriteTable(con, "bil", bil, append = TRUE)

# Insert prices
dbWriteTable(con, "pris", pris, append = TRUE)

  # Check the number of rows in each SQL table
  dbGetQuery(con, "SELECT COUNT(*) FROM forhandler")
dbGetQuery(con, "SELECT COUNT(*) FROM bil")
dbGetQuery(con, "SELECT COUNT(*) FROM pris")



