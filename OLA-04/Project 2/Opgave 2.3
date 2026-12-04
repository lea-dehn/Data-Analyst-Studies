# Opgave 2.3 - Check the view containing the latest car prices

# Check whether the view exists
dbExistsTable(con, "seneste_pris")

# Load the second scraping results

# Read the saved data
koersel2 <- readRDS("koersel2.rds")

# Convert IDs to integers to match MySQL
koersel2$carid <- as.integer(koersel2$carid)
koersel2$dealer_id <- as.integer(koersel2$dealer_id)

# Check the number of cars in the second scraping
nrow(koersel2)

# Check the variable names
names(koersel2)

# Opgave 2.3 - Compare the two scraping results

# Function to identify new, price-changed and sold cars
sammenlign_koersler <- function(con, ny) {
  
  # Get the latest prices of cars that are not sold
  forrige <- dbGetQuery(con, "
    SELECT b.carid, s.price
    FROM bil b
    JOIN seneste_pris s ON b.carid = s.carid
    WHERE b.sold = FALSE;")
  
  list(
    # Cars that are new
    nye = ny |> filter(!carid %in% forrige$carid),
    
    # Cars whose prices have changed
    aendrede = ny |>
      inner_join(forrige, by = "carid",
                 suffix = c("", "_forrige")) |>
      filter(price != price_forrige),
    
    # Cars that have disappeared from the listings
    solgte = forrige |> filter(!carid %in% ny$carid)
  )
}

# Compare the two scraping results
res <- sammenlign_koersler(con, koersel2)

# Check the number of cars in each category
sapply(res, nrow)

# Opgave 2.3 - Update the database with the second scraping

opdater_db <- function(con, res) {
  
  # Run all updates as one transaction
  dbWithTransaction(con, {
    
    # Add new cars and their prices
    if (nrow(res$nye) > 0) {
      nye_bil <- res$nye |>
        select(-price, -scrapedate) |>
        mutate(sold = FALSE)
      
      dbWriteTable(con, "bil", nye_bil, append = TRUE)
      dbWriteTable(con, "pris",
                   res$nye |> select(carid, scrapedate, price),
                   append = TRUE)
    }
    
    # Save changed prices without deleting old prices
    if (nrow(res$aendrede) > 0) {
      dbWriteTable(con, "pris",
                   res$aendrede |> select(carid, scrapedate, price),
                   append = TRUE)
    }
    
    # Mark disappeared cars as sold
    if (nrow(res$solgte) > 0) {
      dbExecute(con, paste0(
        "UPDATE bil SET sold = TRUE WHERE carid IN (",
        paste(res$solgte$carid, collapse = ", "), ");"
      ))
    }
  })
}

# Apply the database update - RUN ONLY ONCE
opdater_db(con, res)

# Verify the updated database
dbGetQuery(con, "SELECT COUNT(*) AS biler FROM bil")
dbGetQuery(con, "SELECT COUNT(*) AS solgte FROM bil WHERE sold = TRUE")
dbGetQuery(con, "SELECT COUNT(*) AS priser FROM pris")

# Opgave 2.3 - Check price history for cars with changed prices
dbGetQuery(con, paste0(
  "SELECT carid, scrapedate, price FROM pris WHERE carid IN (",
  paste(res$aendrede$carid, collapse = ", "),
  ") ORDER BY carid, scrapedate;"
))

# Close the database connection
dbDisconnect(con)

# View the first scraping data
View(bil)

# View the second scraping data
View(koersel2)

# View the cars with changed prices
View(res$aendrede)
