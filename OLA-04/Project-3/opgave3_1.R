# Opgave 3.1  fly over Nordsøen

library(httr)
library(jsonlite)
library(dplyr)
library(ggplot2)
source("util.R")

# bounding box over Nordsøen
lamin <- 52.055129
lamax <- 56.196869
lomin <- -6.065140
lomax <- 4.305954

# byg URL'en
url <- paste0("https://opensky-network.org/api/states/all",
              "?lamin=", lamin, "&lamax=", lamax,
              "&lomin=", lomin, "&lomax=", lomax)

# hent data fra OpenSky
token <- getToken()
res <- GET(url, add_headers(Authorization = paste("Bearer", token)))
stop_for_status(res)   # stopper, hvis API'et returnerer en fejl

data <- fromJSON(content(res, as = "text"))

# tidspunkt for data (Unix-tid = sekunder siden 1.1.1970)
datatid <- as.POSIXct(data$time, origin = "1970-01-01", tz = "Europe/Copenhagen")

# stop, hvis der ikke er nogen fly i bounding boxen
if (is.null(data$states)) stop("Ingen fly i bounding boxen")

# fra liste til dataframe med kolonnenavne
flydf <- as.data.frame(data$states)
colnames(flydf) <- c("icao24", "callsign", "origin_country",
                     "time_position", "last_contact",
                     "longitude", "latitude", "baro_altitude",
                     "on_ground", "velocity", "true_track",
                     "vertical_rate", "sensors", "geo_altitude",
                     "squawk", "spi", "position_source")

# kun fly i luften
flydf$on_ground <- as.logical(flydf$on_ground)
iluften <- flydf |> filter(on_ground == FALSE)

# antal fly pr. land
antal <- iluften |>
  count(origin_country, name = "antal") |>
  arrange(desc(antal))
antal

# kontrol: de to sidste tal skal være ens
nrow(flydf)        # alle fly i bounding boxen
nrow(iluften)      # fly i luften
sum(antal$antal)   # summen af antal pr. land
datatid            # tidspunkt for data

# barplot lande med et fly samles i "Øvrige lande"
antal_plot <- antal |>
  mutate(land = ifelse(antal == 1, "Øvrige lande", origin_country)) |>
  group_by(land) |>
  summarise(antal = sum(antal)) |>
  arrange(antal)

# "Øvrige lande" nederst, resten sorteret efter antal
niveauer <- c("Øvrige lande", setdiff(antal_plot$land, "Øvrige lande"))
antal_plot$land <- factor(antal_plot$land, levels = niveauer)

# aksen slutter ved næste runde tal over den største søjle (fx 150)
ovre <- ceiling(max(antal_plot$antal) / 25) * 25

p <- ggplot(antal_plot, aes(x = land, y = antal)) +
  geom_col(fill = "#2E6DB4", width = 0.7) +
  coord_flip() +
  scale_y_continuous(limits = c(0, ovre),
                     breaks = seq(0, ovre, by = 25),
                     expand = c(0, 0)) +
  labs(title = "Fly i luften over Nordsøen fordelt på oprindelsesland",
       subtitle = paste0("n = ", nrow(iluften),
                         " fly i luften. Lande med ét fly er samlet i 'Øvrige lande'."),
       x = NULL,
       y = "Antal fly",
       caption = paste("Kilde: OpenSky Network, /states/all, data fra",
                       format(datatid, "%d.%m.%Y kl. %H:%M"))) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.margin = margin(10, 20, 10, 10),
        plot.caption = element_text(hjust = 0, colour = "grey40"))
print(p)

ggsave("3_1_barplot.png", plot = p, width = 8, height = 5, dpi = 300, bg = "white")


# gem til opgave 3.2 og 3.3
saveRDS(iluften, "nordsoe_fly.rds")

# flyenes ICAO24-numre i en vektor
icaoer <- iluften$icao24
length(icaoer)
head(icaoer)


