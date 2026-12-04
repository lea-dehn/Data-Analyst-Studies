# ============================================================
# OLA 5 - Opgave 2.1
# Automatisk dataindsamling fra Bilbasen
# ============================================================

# 1. Forretningsforståelse -----------------------------------

# Formålet er at indsamle priser på VW ID.4 over tid.
# Vi anvender to lukkede søgninger:
# Første registrering i henholdsvis 2022 og 2024.


# 2. Dataforståelse ------------------------------------------

Sys.setenv(CHROMOTE_CHROME = "/usr/bin/chromium-browser")

library(chromote)
library(rvest)
library(xml2)
library(dplyr)

# Tidspunkt for indsamling (UTC)
tidspunkt <- format(Sys.time(),
                    "%Y-%m-%d %H:%M:%S", tz = "UTC")

cat("Start:", tidspunkt, "UTC\n")

# Åbn browser
b <- ChromoteSession$new()

# Tom datastruktur
alle_biler <- data.frame()


# 3. Dataindsamling ------------------------------------------

for (year in c(2022, 2024)) {

  p <- 1
  tidligere_id <- integer(0)

  repeat {

    url <- paste0(
      "https://www.bilbasen.dk/brugt/bil/vw/id2314",
      "?fuel=3&includeengroscvr=true&includeleasing=false",
      "&regfrom=", year, "-01",
      "&regto=", year, "-12",
      "&page=", p
    )

    b$Page$navigate(url)
    Sys.sleep(7)

    html <- b$Runtime$evaluate(
      "document.documentElement.outerHTML"
    )$result$value

    page <- read_html(html)

    cars <- html_elements(
      page, "article[data-e2e=search-result-card]"
    )

    if (length(cars) == 0) {
      cat("Ingen annoncer på side", p, "\n")
      break
    }

    links <- cars |>
      html_element("a[data-e2e=search-result-link]") |>
      html_attr("href")

    priser <- cars |>
      html_element("[data-e2e=search-result-price]") |>
      html_text2()

    # Kontroller prisformat
    gyldig_pris <- grepl(
      "^[0-9.]+[[:space:]]*kr\\.$", priser
    )

    data <- data.frame(
      carid = as.integer(sub(".*/", "", links)),
      link = links,
      price = as.integer(gsub("[^0-9]", "", priser)),
      search_year = year,
      scrapedate = substr(tidspunkt, 1, 10),
      collected_at = tidspunkt
    )

    data <- data[which(gyldig_pris), ]

    # Stop hvis siden gentager tidligere annoncer
    if (nrow(data) > 0 &&
        all(data$carid %in% tidligere_id)) {
      cat("Gentaget side:", p, "\n")
      break
    }

    tidligere_id <- c(tidligere_id, data$carid)

    alle_biler <- bind_rows(alle_biler, data)

    cat("År:", year,
        "| Side:", p,
        "| Annoncer:", length(cars),
        "| Gyldige priser:", nrow(data), "\n")

    p <- p + 1
  }
}

b$close()


# 4. Dataklargøring ------------------------------------------

# Fjern manglende værdier
alle_biler <- na.omit(alle_biler)

# Fjern ugyldige priser
alle_biler <- filter(alle_biler, price > 0)

# Fjern dubletter
alle_biler <- distinct(
  alle_biler, carid, .keep_all = TRUE
)


# 5. Evaluering ---------------------------------------------

cat("\nAntal observationer:", nrow(alle_biler), "\n")

print(table(alle_biler$search_year))

print(summary(alle_biler$price))

print(colSums(is.na(alle_biler)))

print(head(alle_biler))

# Kontroller at begge søgninger har observationer
if (!all(c(2022, 2024) %in% alle_biler$search_year)) {
  stop("Fejl: Der mangler data fra en søgning.")
}


# 6. Implementering -----------------------------------------

# Gem midlertidigt til kontrol før indsættelse i MySQL
saveRDS(alle_biler, "/home/ubuntu/ola5/bilbasen_data.rds")

cat("Afsluttet:", format(Sys.time(), tz = "UTC"), "UTC\n")
