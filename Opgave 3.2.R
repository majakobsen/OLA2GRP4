# OPGAVE 3.2
# --------------------------------------------------

# Beregn residualer for de tre modeller, og indsæt i tabellerne fra 3.1
resultater_DI$Residual <-
  resultater_DI$Realvaekst - resultater_DI$Forudsagt

resultater_DST$Residual <-
  resultater_DST$Realvaekst - resultater_DST$Forudsagt

resultater_X1450$Residual <-
  resultater_X1450$Realvaekst - resultater_X1450$Forudsagt

# Vis kvartaler, faktiske værdier, forudsigelser og residualer
View(resultater_DI)
View(resultater_DST)
View(resultater_X1450)

# Saml resultaterne til graferne
residualdata <- rbind(
  data.frame(
    Tidsinterval = resultater_DI$Tidsinterval,
    Model = "DI's forbrugertillidsindikator",
    Forudsagt = resultater_DI$Forudsagt,
    Residual = resultater_DI$Residual
  ),
  data.frame(
    Tidsinterval = resultater_DST$Tidsinterval,
    Model = "DST's forbrugertillidsindikator",
    Forudsagt = resultater_DST$Forudsagt,
    Residual = resultater_DST$Residual
  ),
  data.frame(
    Tidsinterval = resultater_X1450$Tidsinterval,
    Model = "X1450",
    Forudsagt = resultater_X1450$Forudsagt,
    Residual = resultater_X1450$Residual
  )
)

#Lav GG Plot

ggplot(
  residualdata,
  aes(x = Forudsagt, y = Residual)
) +
  geom_point(
    colour = "#1595D3",
    size = 2,
    alpha = 0.7
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    colour = "#666666"
  ) +
  facet_wrap(~ Model, ncol = 2) +
  labs(
    title = "Residualer for DI-, DST- og X1450-modellerne",
    subtitle = "Hvert punkt repræsenterer ét kvartal",
    x = "Forudsagt årlig realvækst (%)",
    y = "Residual (procentpoint)",
    caption = "Kilde: DI, DST Egne beregninger på modellerne fra opgave 2."
  ) +
  theme_minimal()

# --------------------------------------------------
