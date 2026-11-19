
# ============================================================
# DEL 8 – SAMMENLIGN 2025 MED ESTIMERET 2026
# ============================================================

library(dplyr)
library(ggplot2)

# ------------------------------------------------------------
# 31. BEREGN GENNEMSNIT FOR 2025
# ------------------------------------------------------------

# Vi bruger:
# - 2020-priser, kædede værdier
# - Sæsonkorrigerede data
# - Alle fire kvartaler i 2025

gennemsnit_2025 <- forbrug %>%
  filter(
    Prisenhed == "LKV 2020-priser, kædede værdier",
    Sæson == "Y Sæsonkorrigeret",
    aar == 2025
  ) %>%
  group_by(Formål) %>%
  summarise(
    antal_kvartaler_2025 = n_distinct(kvartal),
    gennemsnit_2025 = mean(Værdi, na.rm = TRUE),
    .groups = "drop"
  )

# Kontroller at hver gruppe har fire kvartaler
print(gennemsnit_2025)

stopifnot(all(gennemsnit_2025$antal_kvartaler_2025 == 4))


# ------------------------------------------------------------
# 31.1 BEREGN GENNEMSNIT FOR ESTIMERET 2026
# ------------------------------------------------------------

# hele_2026 indeholder:
# Q1 = faktisk forbrug
# Q2 = faktisk forbrug
# Q3 = estimeret forbrug
# Q4 = estimeret forbrug

# Kontroller at der er fire kvartaler pr. gruppe
kontrol_2026 <- hele_2026 %>%
  group_by(Formål) %>%
  summarise(
    antal_kvartaler = n_distinct(kvartal),
    antal_rækker = n(),
    .groups = "drop"
  )

print(kontrol_2026)

stopifnot(
  all(kontrol_2026$antal_kvartaler == 4),
  all(kontrol_2026$antal_rækker == 4),
  !anyNA(hele_2026$Værdi)
)

# Beregn gennemsnittet af de fire kvartaler
gennemsnit_2026 <- hele_2026 %>%
  group_by(Formål) %>%
  summarise(
    gennemsnit_2026 = mean(Værdi),
    .groups = "drop"
  )

print(gennemsnit_2026)


# ------------------------------------------------------------
# 32. BEREGN ÆNDRING FRA 2025 TIL ESTIMERET 2026
# ------------------------------------------------------------

# Kontroller at de samme forbrugsgrupper findes i begge år
stopifnot(
  setequal(gennemsnit_2025$Formål, gennemsnit_2026$Formål)
)

# Merge de to datasæt
sammenligning_2025_2026 <- gennemsnit_2025 %>%
  left_join(
    gennemsnit_2026,
    by = "Formål"
  ) %>%
  mutate(
    vaekst_pct =
      (gennemsnit_2026 / gennemsnit_2025 - 1) * 100
  ) %>%
  arrange(desc(vaekst_pct))

# Vis den færdige sammenligning
print(sammenligning_2025_2026)


# ------------------------------------------------------------
# 33. GRAF – 2025 SAMMENLIGNET MED ESTIMERET 2026
# ------------------------------------------------------------

# Gør navnene lettere at læse
graf_2025_2026 <- sammenligning_2025_2026 %>%
  mutate(
    Formål_navn = substr(Formål, 5, 100)
  )

# Opret grafen
ggplot(
  graf_2025_2026,
  aes(
    x = reorder(Formål_navn, vaekst_pct),
    y = vaekst_pct,
    fill = vaekst_pct < 0
  )
) +
  
  # Søjler for procentvis ændring
  geom_col(
    width = 0.7
  ) +
  
  # Vis procenttal ved søjlerne
  geom_text(
    aes(
      label = paste0(round(vaekst_pct, 1), " %")
    ),
    hjust = ifelse(
      graf_2025_2026$vaekst_pct >= 0,
      -0.15,
      1.15
    ),
    size = 3.5
  ) +
  
  # Blå = positiv udvikling
  # Rød = negativ udvikling
  scale_fill_manual(
    values = c(
      "FALSE" = "steelblue",
      "TRUE" = "indianred"
    ),
    guide = "none"
  ) +
  
  # Vend grafen
  coord_flip() +
  
  # Nul-linje
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  # Procent på aksen
  scale_y_continuous(
    labels = function(x) paste0(x, " %"),
    expand = expansion(mult = c(0.12, 0.15))
  ) +
  
  # Titler og akser
  labs(
    title = "Estimeret real udvikling i forbruget fra 2025 til 2026",
    subtitle = "2025: faktiske data | 2026: Q1-Q2 faktiske, Q3-Q4 estimerede",
    x = NULL,
    y = "Ændring fra 2025 til 2026",
    caption = "Kilde: Danmarks Statistik, NKHC021. Egne beregninger"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5,
      margin = margin(b = 10)
    ),
    
    plot.subtitle = element_text(
      size = 11,
      hjust = 0.5,
      margin = margin(b = 35)
    ),
    
    plot.title.position = "plot",
    
    axis.text.y = element_text(size = 10),
    axis.text.x = element_text(size = 10),
    
    axis.title.x = element_text(
      size = 11,
      face = "bold",
      margin = margin(t = 12)
    ),
    
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    
    plot.caption = element_text(
      size = 9,
      hjust = 0,
      margin = margin(t = 20)
    ),
    
    plot.margin = margin(
      t = 20,
      r = 40,
      b = 20,
      l = 30
    )
  )
