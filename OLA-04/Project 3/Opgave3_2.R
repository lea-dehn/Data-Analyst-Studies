# Opgave 3.2 normalt fly og cirklende fly

library(httr)
library(jsonlite)
library(dplyr)
library(ggplot2)
source("util.R")

# normalt fly: brug den gemte rute, hvis den findes – ellers hent en ny
if (file.exists("normalt_fly.rds")) {
  normal <- readRDS("normalt_fly.rds")
} else {
  iluften <- readRDS("nordsoe_fly.rds")   # flyene fra opgave 3.1
  icaoer <- iluften$icao24
  token <- getToken()
  
  # prøv flyene ét ad gangen, indtil et track lykkes (højst 20 forsøg)
  normal <- NULL
  i <- 1
  maks <- min(20, length(icaoer))
  while (is.null(normal) && i <= maks) {
    normal <- hentTrack(icaoer[i], token)
    i <- i + 1
  }
  if (is.null(normal)) stop("Ingen tilgængelige tracks fundet")
  saveRDS(normal, "normalt_fly.rds")      # gem, så resultatet kan genskabes
}
normal$callsign[1]   # hvilket fly?
nrow(normal)         # antal punkter på ruten

# cirklende fly fra opgavens RDS-filer
cirkel <- readRDS("circjet.rds")
cirkel$callsign[1]
nrow(cirkel)

# sørg for at kolonnerne har samme type i begge dataframes
talkolonner <- c("time", "lat", "lng", "alt", "crs")
normal[talkolonner] <- lapply(normal[talkolonner], as.numeric)
cirkel[talkolonner] <- lapply(cirkel[talkolonner], as.numeric)
normal$grd <- as.logical(normal$grd)
cirkel$grd <- as.logical(cirkel$grd)

# saml begge fly i én dataframe
normal$type <- "Normalt fly"
cirkel$type <- "Cirklende fly"
begge <- bind_rows(normal, cirkel) |>
  group_by(type) |>
  arrange(time, .by_group = TRUE) |>                                          # sørg for tidsorden
  mutate(minutter = (time - min(time)) / 60,                                  # tid fra start i minutter
         varighed = lead(minutter, default = last(minutter)) - minutter) |>   # minutter til næste punkt
  ungroup()

# fælles udseende for begge plots: sort, tydelig tekst og lyse gitterlinjer
tema <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        strip.text = element_text(face = "bold", size = 12, colour = "black"),
        axis.text = element_text(colour = "black"),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "grey90"),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, colour = "grey30"))

# kilde: to datakilder
normaltid <- as.POSIXct(min(normal$time), origin = "1970-01-01", tz = "Europe/Copenhagen")
kilde <- paste0("Kilde: OpenSky Network, /tracks/all (normalt fly, ",
                format(normaltid, "%d.%m.%Y"), ")\n",
                "og opgavens RDS-fil circjet.rds (cirklende fly, 23.10.2025)")

# plot 1: ruten på kortet (hvert fly i sin egen skala)
p1 <- ggplot(begge, aes(x = lng, y = lat)) +
  geom_path(colour = "#2E6DB4", linewidth = 0.7) +
  facet_wrap(~ type, scales = "free") +
  labs(title = "Rute: normalt fly og cirklende fly",
       x = "Longitude", y = "Latitude", caption = kilde) +
  tema +
  theme(text = element_text(size = 14))   # større tekst, så figuren kan læses i rapporten
print(p1)
ggsave("3_2_rute.png", p1, width = 11, height = 6.5, dpi = 300, bg = "white")

# plot 2: rosediagram – estimeret tid i hver retning
# (vi antager, at kursen er uændret indtil næste målepunkt)
p2 <- ggplot(begge, aes(x = crs, weight = varighed)) +
  geom_histogram(binwidth = 15, boundary = 0, fill = "#2E6DB4", colour = "white") +
  coord_polar(start = 0) +   # nord øverst, med uret
  scale_x_continuous(limits = c(0, 360),
                     breaks = c(0, 90, 180, 270),
                     labels = c("N", "Ø", "S", "V")) +
  facet_wrap(~ type) +
  labs(title = "Kursfordeling: normalt fly og cirklende fly",
       subtitle = "Estimeret tid (minutter) i hver retning mellem målepunkterne",
       x = NULL, y = NULL, caption = kilde) +
  tema +
  theme(axis.text.x = element_text(face = "bold", size = 12))   # N, Ø, S, V tydeligt
print(p2)
ggsave("3_2_kurs.png", p2, width = 8, height = 4.5, dpi = 300, bg = "white")
