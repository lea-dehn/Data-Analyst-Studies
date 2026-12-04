library(DBI)
library(RMariaDB)
library(dplyr)

# Create the .Renviron file if it doesn't exist
file.create("~/.Renviron")

# Open the file
file.edit("~/.Renviron")

# Load the database packages
library(DBI)
library(RMariaDB)

# Connect to the Bilbasen database
con <- DBI::dbConnect(
  RMariaDB::MariaDB(),
  host = "localhost",
  user = "root",
  password = Sys.getenv("localpw"),
  dbname = "bilbasen",
  port = 3306
)

# Check the connection
DBI::dbIsValid(con)

