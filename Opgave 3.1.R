# OPGAVE 3.1 – MODELLERNES FORUDSIGELSER
# --------------------------------------------------

# DI-modellen
resultater_DI <- forbrug_DI |>
  select(Tidsinterval, Realvaekst, DI_FTI) |>
  mutate(
    Forudsagt = coef(model_DI)[["(Intercept)"]] +
      coef(model_DI)[["DI_FTI"]] * DI_FTI
  )

# DST-modellen
resultater_DST <- forbrug_DST |>
  select(Tidsinterval, Realvaekst, DST_FTI) |>
  mutate(
    Forudsagt = coef(model_DST)[["(Intercept)"]] +
      coef(model_DST)[["DST_FTI"]] * DST_FTI
  )

# X1450-modellen
resultater_X1450 <- forbrug_X1450 |>
  select(Tidsinterval, Realvaekst, X1450) |>
  mutate(
    Forudsagt = coef(model_X1450)[["(Intercept)"]] +
      coef(model_X1450)[["X1450"]] * X1450
  )

# Saml de tre modellers forudsigelser for alle fælles kvartaler
SamletResultat <- resultater_DI |>
  select(Tidsinterval, Realvaekst, Forudsagt_DI = Forudsagt) |>
  inner_join(
    resultater_DST |>
      select(Tidsinterval, Forudsagt_DST = Forudsagt),
    by = "Tidsinterval"
  ) |>
  inner_join(
    resultater_X1450 |>
      select(Tidsinterval, Forudsagt_X1450 = Forudsagt),
    by = "Tidsinterval"
  ) |>
  arrange(Tidsinterval)

# Udvælg kvartaler til tabellen i opgaven
# Afrund kun præsentationstabellen, så beregningerne bevarer præcisionen
UdvalgteResultater <- SamletResultat |>
  filter(
    Tidsinterval %in% c(
      "2000K1", "2000K2",
      "2018K1", "2018K2",
      "2026K1", "2026K2"
    )
  ) |>
  transmute(
    Kvartal = Tidsinterval,
    `Faktisk realvækst (%)` = round(Realvaekst, 2),
    `Forudsagt – DI (%)` = round(Forudsagt_DI, 2),
    `Forudsagt – DST (%)` = round(Forudsagt_DST, 2),
    `Forudsagt – X1450 (%)` = round(Forudsagt_X1450, 2)
  )

View(UdvalgteResultater)

#Ekstra graf

library(ggplot2)
library(tidyr)
library(dplyr)

# Klargør data
Grafdata <- SamletResultat |>
  mutate(
    Kvartal = as.numeric(substr(Tidsinterval, 1, 4)) +
      (as.numeric(substr(Tidsinterval, 6, 6)) - 1) / 4
  )

# Kriseperioder og placering af titler
Kriser <- data.frame(
  Krise = c("Finanskrise", "Corona", "Energikrise", "Krigen i Iran"),
  Start = c(2008.50, 2020.00, 2021.00, 2026.00) - 0.125,
  Slut = c(
    2009.75, 2022.00, 2023.75,
    max(Grafdata$Kvartal, na.rm = TRUE)
  ) + 0.125,
  Titelniveau = c(0.05, 0.05, 0.15, 0.05)
) |>
  filter(
    Start <= max(Grafdata$Kvartal, na.rm = TRUE) + 0.125,
    Slut >= min(Grafdata$Kvartal, na.rm = TRUE) - 0.125
  )

# Grafens højde
Ybund <- min(
  Grafdata$Realvaekst,
  Grafdata$Forudsagt_DI,
  Grafdata$Forudsagt_DST,
  Grafdata$Forudsagt_X1450,
  0, na.rm = TRUE
) - 1

Ytop <- max(
  Grafdata$Realvaekst,
  Grafdata$Forudsagt_DI,
  Grafdata$Forudsagt_DST,
  Grafdata$Forudsagt_X1450,
  0, na.rm = TRUE
) + 1

# Diagonale streger til skravering
Skravering <- bind_rows(lapply(seq_len(nrow(Kriser)), function(i) {
  x <- seq(Kriser$Start[i] - 0.6, Kriser$Slut[i], by = 0.18)
  
  data.frame(
    x = pmax(x, Kriser$Start[i]),
    xend = pmin(x + 0.6, Kriser$Slut[i]),
    y = Ybund +
      (pmax(x, Kriser$Start[i]) - x) / 0.6 * (Ytop - Ybund),
    yend = Ybund +
      (pmin(x + 0.6, Kriser$Slut[i]) - x) / 0.6 * (Ytop - Ybund)
  )
}))

Forudsigelser <- Grafdata |>
  pivot_longer(
    cols = c(Forudsagt_DI, Forudsagt_DST, Forudsagt_X1450),
    names_to = "Model",
    values_to = "Forudsagt"
  )

# Tegn grafen
ggplot() +
  geom_rect(
    data = Kriser,
    aes(xmin = Start, xmax = Slut),
    ymin = Ybund,
    ymax = Ytop,
    fill = "grey70",
    alpha = 0.10
  ) +
  geom_segment(
    data = Skravering,
    aes(x = x, xend = xend, y = y, yend = yend),
    color = "grey65",
    linewidth = 0.25,
    alpha = 0.45
  ) +
  geom_hline(
    yintercept = 0,
    color = "grey60",
    linewidth = 0.4
  ) +
  geom_col(
    data = Grafdata,
    aes(x = Kvartal, y = Realvaekst, fill = "Faktisk realvækst"),
    width = 0.20,
    alpha = 0.45
  ) +
  geom_line(
    data = Forudsigelser,
    aes(x = Kvartal, y = Forudsagt, color = Model),
    linewidth = 1
  ) +
  geom_text(
    data = Kriser,
    aes(
      x = (Start + Slut) / 2,
      y = Ytop + Titelniveau * (Ytop - Ybund),
      label = Krise
    ),
    color = "#17324D",
    fontface = "bold",
    size = 3.5
  ) +
  scale_fill_manual(
    name = NULL,
    values = c("Faktisk realvækst" = "grey50")
  ) +
  scale_color_manual(
    name = NULL,
    breaks = c("Forudsagt_DI", "Forudsagt_DST", "Forudsagt_X1450"),
    values = c(
      "Forudsagt_DI" = "#008D91",
      "Forudsagt_DST" = "#E58B32",
      "Forudsagt_X1450" = "#7556A6"
    ),
    labels = c("DI-forudsigelse", "DST-forudsigelse", "X1450-forudsigelse")
  ) +
  scale_x_continuous(
    breaks = seq(2000, 2030, by = 5),
    minor_breaks = NULL,
    expand = expansion(mult = c(0.02, 0.05))
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, " %"),
    expand = expansion(mult = c(0.02, 0.08))
  ) +
  labs(
    title = "Større kriser fanges ikke af modellen",
    subtitle = "Faktisk realvækst i privatforbruget og modeller baseret på DI, DST og X1450",
    x = NULL,
    y = "Realvækst (%)",
    caption = paste0(
      "Data: Danmarks Statistik og Dansk Industri (DI). Egne beregninger.\n",
      "Finanskrise 2008K3–2009K4: DST, Mobilitet og ændring i løn.\n",
      "Corona 2020K1–2022K1: Statsministeriet, 11.03.2020; Sundhedsministeriet, januar 2022.\n",
      "Energikrise 2021K1–2023K4: Energistyrelsen, Energistatistik 2023, s. 47.\n",
      "Krigen i Iran fra 2026K1: Nationalbanken, Finansiel stabilitet, 1. halvår 2026.\n",
      "Anm.: Egne periodeafgrænsninger. Iran-feltet vises frem til sidste kvartal i data."
    )
  ) +
  guides(
    fill = guide_legend(order = 1),
    color = guide_legend(order = 2)
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      size = 20,
      face = "bold",
      color = "#17324D"
    ),
    plot.subtitle = element_text(
      size = 11,
      color = "grey40",
      margin = margin(b = 12)
    ),
    legend.position = "top",
    legend.justification = "left",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"),
    plot.caption = element_text(
      size = 8,
      color = "grey45",
      hjust = 0,
      lineheight = 1.15,
      margin = margin(t = 15)
    ),
    plot.margin = margin(15, 25, 15, 15),
    plot.background = element_rect(fill = "white", color = NA)
  )

ggsave(
  filename = "Realvaekst_og_kriser2.png",
  plot = last_plot(),
  width = 16,
  height = 9,
  units = "in",
  dpi = 300,
  bg = "white"
)

# Vis, hvor billedet er gemt
normalizePath("Realvaekst_og_kriser.png")

# --------------------------------------------------
