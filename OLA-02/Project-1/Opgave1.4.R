#Opgave 1.4 Plot

library(ggplot2)

bolig_plot <- bolig_merge %>%
  filter(!is.na(bycat)) %>%
  count(bycat) %>%
  mutate(
    procent = n / sum(n) * 100,
    bycat = factor(
      bycat,
      levels = c(
        "landsby",
        "lille by",
        "almindelig by",
        "større by",
        "storby"
      )
    )
  )

ggplot(bolig_plot, aes(x = bycat, y = procent, fill = bycat)) +
  geom_col() +
  geom_text(
    aes(label = paste0(round(procent, 1), "%")),
    vjust = -0.5
  ) +
  labs(
    title = "Boliger fordelt på bykategori",
    x = "Bykategori",
    y = "Andel af boliger (%)",
    fill = "Bykategori"
  ) +
  theme_minimal()
