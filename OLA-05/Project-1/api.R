
# OLA 5 - Opgave 1
# REST API til IoT-sensordata

library(plumber)

# Indlæs sensordata
test1 <- read.csv("Test_1_g_frem_og_tilbage.csv")
test2 <- read.csv("Test_2_g_hurtigt_frem_og_tilbage.csv")
test3 <- read.csv("test_3_g_side_om_side_kryds.csv")

# Tilføj test-ID
test1$test_id <- 1
test2$test_id <- 2
test3$test_id <- 3

# Saml alle målinger
measurements <- rbind(test1, test2, test3)

#* Alle sensormålinger
#* @get /measurements
function() {
  measurements
}

#* Test 1 - Frem og tilbage
#* @get /test1
function() {
  test1
}

#* Test 2 - Hurtigt frem og tilbage
#* @get /test2
function() {
  test2
}

#* Test 3 - Side om side og kryds
#* @get /test3
function() {
  test3
}
