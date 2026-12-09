#Opgave 2

# Kør hele filen fra toppen med Source i RStudio.
# Ingen Excel-filer eller objekter fra tidligere kørsler er nødvendige.

# PAKKER
library(dkstat)
library(tidyr)
library(ggplot2)

# --------------------------------------------------
# PRIVATFORBRUG
# --------------------------------------------------

# Hent metadata og find tabellens variabelnavne
privatforbrug_meta <- dst_meta("NKN1", lang = "da")
variable <- privatforbrug_meta$variables
ids <- variable$id[match(
  c("transaktion", "prisenhed", "sæsonkorrigering", "tid"),
  tolower(trimws(variable$text))
)]

# Hent sæsonkorrigeret privatforbrug i kædede 2020-priser
privatforbrug_filters <- setNames(
  list(
    "P.31 Privatforbrug",
    "2020-priser, kædede værdier, (mia. kr.)",
    "Sæsonkorrigeret",
    "*"
  ),
  ids
)

privatforbrug_raw <- dst_get_data(
  table = "NKN1",
  query = privatforbrug_filters,
  meta_data = privatforbrug_meta,
  lang = "da",
  parse_dst_tid = FALSE
)

# Vælg perioden og sortér kvartalerne
privatforbrug_raw <- privatforbrug_raw[
  privatforbrug_raw$TID >= "1999K1",
]

privatforbrug_raw <- privatforbrug_raw[order(privatforbrug_raw$TID), ]

# Nyt rent dataframe
privatforbrug <- data.frame(
  Tidsinterval = as.character(privatforbrug_raw$TID),
  Privatforbrug = privatforbrug_raw$value
)

# Kontrollér, at der er én observation pr. kvartal uden huller
kvartalsnummer <- as.integer(substr(privatforbrug$Tidsinterval, 1, 4)) * 4 +
  as.integer(substr(privatforbrug$Tidsinterval, 6, 6))
stopifnot(nrow(privatforbrug) > 4, all(diff(kvartalsnummer) == 1))

# Årlig realvækst: samme kvartal sammenlignet med året før
privatforbrug$Realvaekst <- c(
  rep(NA, 4),
  (
    privatforbrug$Privatforbrug[5:nrow(privatforbrug)] /
      privatforbrug$Privatforbrug[1:(nrow(privatforbrug) - 4)] - 1
  ) * 100
)

# --------------------------------------------------
# HENT FORBRUGERTILLID
# --------------------------------------------------

meta <- dst_meta("FORV1", lang = "da")
navne <- meta$values$INDIKATOR$text

# Find de præcise navne i metadata
# De første seks serier er DST's indikator og fem spørgsmål.
# Den sidste serie bruges til DI's fjerde spørgsmål.
# Normalisér mellemrum til søgningen; behold originalnavnene til API-kaldet.
soegenavne <- tolower(navne)
soegenavne <- gsub("[[:space:]\u00a0]+", " ", soegenavne, perl = TRUE)

moenstre <- c(
  "forbrugertillidsindikator",
  "familiens.*i dag.*siden",
  "familiens.* om .*sammenlignet",
  "danmarks.*i dag.*siden",
  "danmarks.* om .*sammenlignet",
  "anskaffelse.*fordelagtigt",
  "anskaffelse.*12"
)

spoergsmaal <- character(7)
for (i in 1:7) {
  fundet <- navne[grepl(moenstre[i], soegenavne)]
  
  if (length(fundet) != 1) {
    stop(paste0(
      "Spørgsmål ", i, " gav ", length(fundet), " match.\n",
      "Indikatornavne fra DST:\n", paste(navne, collapse = "\n")
    ))
  }
  
  spoergsmaal[i] <- fundet
}

# De samme 11 spørgsmål som i OLA 3 bruges til at beregne X1450.
alle_spoergsmaal <- navne[
  !grepl("Forbrugertillidsindikatoren|Anser det som fornuftigt", navne)
]
stopifnot(length(alle_spoergsmaal) == 11)
spoergsmaal_data <- unique(c(spoergsmaal, alle_spoergsmaal))

forventninger <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = spoergsmaal_data, Tid = "*"),
  meta_data = meta,
  lang = "da",
  parse_dst_tid = FALSE
)

forventninger <- forventninger[
  forventninger$TID >= "1999M01",
]
# Fjern eventuelle koder foran indikatornavnene
for (i in seq_along(spoergsmaal_data)) {
  valgt <- endsWith(as.character(forventninger$INDIKATOR), spoergsmaal_data[i])
  forventninger$INDIKATOR[valgt] <- spoergsmaal_data[i]
}
stopifnot(
  all(forventninger$INDIKATOR %in% spoergsmaal_data),
  !anyDuplicated(forventninger[c("TID", "INDIKATOR")])
)

# Én række pr. måned og spørgsmålene som kolonner
forventninger <- pivot_wider(
  forventninger,
  id_cols = TID,
  names_from = INDIKATOR,
  values_from = value
)
forventninger <- as.data.frame(forventninger)
forventninger <- forventninger[
  order(forventninger$TID),
  c("TID", spoergsmaal_data)
]

# DST: seks serier frem til september 2026
ftillid <- forventninger[, c("TID", spoergsmaal[1:6])]

#de fire spørgsmål der bruges til di-fti
DIFTI_raw <- forventninger[
  ,
  c("TID", spoergsmaal[c(2, 4, 6, 7)])
]

DIFTI <- DIFTI_raw

# --------------------------------------------------
# FORBRUGERTILLID FRA MÅNEDER TIL KVARTALER
# --------------------------------------------------

# Find kvartalet for hver måned
maaned <- as.integer(substr(forventninger$TID, 6, 7))
tidsinterval <- paste0(
  substr(forventninger$TID, 1, 4),
  "K",
  (maaned - 1) %/% 3 + 1
)
kvartaler <- sort(unique(tidsinterval))

# Opret én række pr. kvartal og én kolonne pr. indikator
forventninger_kvt <- data.frame(Tidsinterval = kvartaler)
for (j in seq_along(spoergsmaal_data)) {
  forventninger_kvt[[spoergsmaal_data[j]]] <- NA_real_
}

# Beregn gennemsnit af de tre måneder i hvert kvartal
for (i in seq_along(kvartaler)) {
  raekker <- which(tidsinterval == kvartaler[i])
  
  for (j in seq_along(spoergsmaal_data)) {
    vaerdier <- forventninger[[spoergsmaal_data[j]]][raekker]
    
    # Behold NA, hvis kvartalet mangler gyldige månedstal
    if (length(vaerdier) == 3 && all(is.finite(vaerdier))) {
      forventninger_kvt[i, j + 1] <- mean(vaerdier)
    }
  }
}

ftillid_kvt <- forventninger_kvt[, c("Tidsinterval", spoergsmaal[1:6])]

# DST's offentliggjorte indikator, som kvartalsgennemsnit
DST_FTI <- data.frame(
  Tidsinterval = ftillid_kvt$Tidsinterval,
  DST_FTI = ftillid_kvt[[spoergsmaal[1]]]
)

# Beregn X1450 på samme måde som i OLA 3: gennemsnittet af seks spørgsmål.
# OLA 3's kombinationsrækkefølge giver X1450 som kombination nr. 427 af 6.
x1450_spoergsmaal <- combn(alle_spoergsmaal, 6)[, 427]
x1450_vaerdier <- forventninger_kvt[, x1450_spoergsmaal, drop = FALSE]
x1450_f6_f8 <- grepl("^F(6|8) ", names(x1450_vaerdier))
if (any(x1450_f6_f8)) {
  x1450_vaerdier[, x1450_f6_f8] <-
    -x1450_vaerdier[, x1450_f6_f8, drop = FALSE]
}
X1450_kvt <- data.frame(
  Tidsinterval = forventninger_kvt$Tidsinterval,
  X1450 = rowMeans(x1450_vaerdier, na.rm = FALSE)
)

#di's fire spørgsmål pr. kvartal
DIFTI_kvt <- forventninger_kvt[
  ,
  c("Tidsinterval", spoergsmaal[c(2, 4, 6, 7)])
]
names(DIFTI_kvt) <- c(
  "Tidsinterval", "fm_nu", "dk_nu",
  "forbrugsgoder_nu", "forbrugsgoder_frem"
)

# Samme beregning som i din oprindelige kode: lige vægt til de fire spørgsmål
DIFTI_kvt$DI_FTI <- (
  DIFTI_kvt$fm_nu +
    DIFTI_kvt$dk_nu +
    DIFTI_kvt$forbrugsgoder_nu +
    DIFTI_kvt$forbrugsgoder_frem
) / 4

# --------------------------------------------------
# SAMMENKOBLING OG SIMPLE REGRESSIONER
# --------------------------------------------------

forbrug_DI <- merge(DIFTI_kvt, privatforbrug, by = "Tidsinterval", sort = TRUE)
forbrug_DST <- merge(DST_FTI, privatforbrug, by = "Tidsinterval", sort = TRUE)
forbrug_X1450 <- merge(X1450_kvt, privatforbrug, by = "Tidsinterval", sort = TRUE)

# Fjern observationer uden gyldige værdier fra analysedatasættene
forbrug_DI <- forbrug_DI[
  is.finite(forbrug_DI$Realvaekst) & is.finite(forbrug_DI$DI_FTI),
]
forbrug_DST <- forbrug_DST[
  is.finite(forbrug_DST$Realvaekst) & is.finite(forbrug_DST$DST_FTI),
]
forbrug_X1450 <- forbrug_X1450[
  is.finite(forbrug_X1450$Realvaekst) & is.finite(forbrug_X1450$X1450),
]
# Brug observerede realvæksttal til og med 2026K3.
forbrug_DI <- forbrug_DI[forbrug_DI$Tidsinterval <= "2026K3", ]
forbrug_DST <- forbrug_DST[forbrug_DST$Tidsinterval <= "2026K3", ]
forbrug_X1450 <- forbrug_X1450[forbrug_X1450$Tidsinterval <= "2026K3", ]
stopifnot(nrow(forbrug_DI) > 2, nrow(forbrug_DST) > 2, nrow(forbrug_X1450) > 2)

model_DI <- lm(Realvaekst ~ DI_FTI, data = forbrug_DI)
model_DST <- lm(Realvaekst ~ DST_FTI, data = forbrug_DST)
model_X1450 <- lm(Realvaekst ~ X1450, data = forbrug_X1450)
print(summary(model_DST))

# --------------------------------------------------
# MULTIPLE REGRESSIONER
# --------------------------------------------------

ftillidSPG <- ftillid_kvt[, c("Tidsinterval", spoergsmaal[2:6])]
names(ftillidSPG) <- c(
  "Tidsinterval", "fm_nu", "fm_frem", "dk_nu", "dk_frem", "forbrugsgoder"
)

forbrug_regression <- merge(
  ftillidSPG, privatforbrug,
  by = "Tidsinterval", sort = TRUE
)
forbrug_regression <- forbrug_regression[
  complete.cases(forbrug_regression),
]
stopifnot(nrow(forbrug_regression) > 6)

model_forbrug <- lm(
  Realvaekst ~ fm_nu + fm_frem + dk_nu + dk_frem + forbrugsgoder,
  data = forbrug_regression
)
print(summary(model_forbrug))

# Begræns perioden til 2000K1-2021K2
regressionRIGTIG <- forbrug_regression[
  forbrug_regression$Tidsinterval >= "2000K1" &
    forbrug_regression$Tidsinterval <= "2021K2",
]
stopifnot(nrow(regressionRIGTIG) > 6)

modelRIGTIG <- lm(
  Realvaekst ~ fm_nu + fm_frem + dk_nu + dk_frem + forbrugsgoder,
  data = regressionRIGTIG
)
print(summary(modelRIGTIG))

# --------------------------------------------------
# FÆLLES STIL TIL GRAFERNE
# --------------------------------------------------

farve_realvaekst <- "#1595D3"
farve_fti <- "#666666"
farve_grid <- "#D9D9D9"
skalering <- 25 / 8

# --------------------------------------------------
# GRAF: DI-FTI OG PRIVATFORBRUGETS REALVÆKST
# --------------------------------------------------

graf_DI <- ggplot(forbrug_DI, aes(x = Tidsinterval)) +
  
  # Realvækst som blå søjler
  geom_col(
    aes(y = Realvaekst * skalering),
    fill = farve_realvaekst,
    width = 0.8
  ) +
  
  # Forbrugertillid som grå linje
  geom_line(
    aes(y = DI_FTI, group = 1),
    colour = farve_fti,
    linewidth = 1
  ) +
  
  # Venstre og højre y-akse
  scale_y_continuous(
    name = "Nettotal",
    sec.axis = sec_axis(~ . / skalering, name = "Pct.")
  ) +
  
  # Vis årstal ved første kvartal
  scale_x_discrete(
    breaks = forbrug_DI$Tidsinterval[grepl("K1$", forbrug_DI$Tidsinterval)],
    labels = substr(
      forbrug_DI$Tidsinterval[grepl("K1$", forbrug_DI$Tidsinterval)], 1, 4
    )
  ) +
  
  labs(
    title = "DI-forbrugertillid og privatforbrugets realvækst",
    subtitle = "Grå linje: DI-FTI · Blå søjler: årlig realvækst",
    x = NULL,
    caption = "Kilde: Danmarks Statistik. Egne beregninger.\nDI-FTI: simpelt gennemsnit af de fire udvalgte spørgsmål."
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 8),
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5),
    panel.grid.major.y = element_line(colour = farve_grid, linewidth = 0.5),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(size = 8, hjust = 0)
  )

print(graf_DI)

# --------------------------------------------------
# GRAF: DST-FTI OG PRIVATFORBRUGETS REALVÆKST
# --------------------------------------------------

graf_DST <- ggplot(forbrug_DST, aes(x = Tidsinterval)) +
  
  # Realvækst som blå søjler
  geom_col(
    aes(y = Realvaekst * skalering),
    fill = farve_realvaekst,
    width = 0.8
  ) +
  
  # Forbrugertillid som grå linje
  geom_line(
    aes(y = DST_FTI, group = 1),
    colour = farve_fti,
    linewidth = 1
  ) +
  
  # Venstre og højre y-akse
  scale_y_continuous(
    name = "Nettotal",
    sec.axis = sec_axis(~ . / skalering, name = "Pct.")
  ) +
  
  # Vis årstal ved første kvartal
  scale_x_discrete(
    breaks = forbrug_DST$Tidsinterval[grepl("K1$", forbrug_DST$Tidsinterval)],
    labels = substr(
      forbrug_DST$Tidsinterval[grepl("K1$", forbrug_DST$Tidsinterval)], 1, 4
    )
  ) +
  
  labs(
    title = "DST-forbrugertillid og privatforbrugets realvækst",
    subtitle = "Grå linje: DST-FTI · Blå søjler: årlig realvækst",
    x = NULL,
    caption = "Kilde: Danmarks Statistik. Egne beregninger.\nDST-FTI: kvartalsgennemsnit af den offentliggjorte indikator."
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 8),
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5),
    panel.grid.major.y = element_line(colour = farve_grid, linewidth = 0.5),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(size = 8, hjust = 0)
  )

print(graf_DST)

# GRAF: X1450 OG PRIVATFORBRUGETS REALVÆKST
forbrug_X1450$X1450 <- as.numeric(forbrug_X1450$X1450)
graf_X1450 <- ggplot(forbrug_X1450, aes(x = Tidsinterval)) +
  geom_col(
    aes(y = Realvaekst * skalering),
    fill = farve_realvaekst,
    width = 0.8
  ) +
  geom_line(
    aes(y = X1450, group = 1),
    colour = farve_fti,
    linewidth = 1
  ) +
  scale_y_continuous(
    name = "Nettotal",
    sec.axis = sec_axis(~ . / skalering, name = "Pct.")
  ) +
  scale_x_discrete(
    breaks = forbrug_X1450$Tidsinterval[grepl("K1$", forbrug_X1450$Tidsinterval)],
    labels = substr(
      forbrug_X1450$Tidsinterval[grepl("K1$", forbrug_X1450$Tidsinterval)], 1, 4
    )
  ) +
  labs(
    title = "X1450 og privatforbrugets realvækst",
    subtitle = "Grå linje: X1450 · Blå søjler: årlig realvækst",
    x = NULL,
    caption = "Kilde: Danmarks Statistik. Egne beregninger. X1450 beregnet som i OLA 3."
  ) +
  theme_minimal()

print(graf_X1450)
#Producer grafer. starter med en koefficientgraf
#først hent koefficienter fra modelRIGTIG

koefRIGTIG <- data.frame(
  Variabel = c("fm_nu", "fm_frem", "dk_nu", "dk_frem", "forbrugsgoder"),
  Koefficient = coef(modelRIGTIG)[-1]
)

#Variabelnavne ændres

koefRIGTIG$Variabel <- c(
  "Familiens økonomi nu",
  "Familiens økonomi frem",
  "Danmarks økonomi nu",
  "Danmarks økonomi frem",
  "Forbrugsgoder nu"
)

#Selve grafen m. ggplot2

# Graf over koefficienterne i den multiple lineære regression
# Hver søjle viser koefficienten for én af de 5 X-variable

# Søjler over 0 = positiv sammenhæng med realvæksten
# Søjler under 0 = negativ sammenhæng med realvæksten

# Højden på søjlen viser størrelsen på koefficienten
# Koefficienterne skal forstås "alt andet lige",
# altså når de andre X-variable holdes konstante

# Grafen viser også:
# - perioden 2000K1-2021K2
# - modellens justerede R²
# - kilde: Danmarks Statistik
# - at grafen er lavet i R
# - dato for udarbejdelse

#Næste graf som påviser faktisk vs. forudsagt realvækst (i privatøkonomien)
#Hent Y-værdier fra modelRIGTIG og forudsigende værdier fra X-variable også modelRIGTIG

# Forudsagte værdier ovenfor er tilpasning på estimationsdata, ikke en prognosetest.
# Se datasæt i RStudio med fx View(ftillid_kvt) eller View(DIFTI_raw).


#OPG2.2

#Bruger seneste observerede DST-FTI fra 2026K3 til K4-prognosen
ny_DST <- DST_FTI[
  DST_FTI$Tidsinterval == "2026K3",
  "DST_FTI",
  drop = FALSE
]

#Forudsig den årlige realvækst
forudsig_DST_2026K4 <- predict(
  model_DST,
  newdata = ny_DST
)

forudsig_DST_2026K4


#Bruger seneste observerede DI-FTI fra 2026K3 til K4-prognosen
ny_DI <- DIFTI_kvt[
  DIFTI_kvt$Tidsinterval == "2026K3",
  "DI_FTI",
  drop = FALSE
]

#forudsig den årlige realvækst
forudsig_DI_2026K4 <- predict(
  model_DI,
  newdata = ny_DI
)

forudsig_DI_2026K4

#Bruger seneste observerede X1450 fra 2026K3 til K4-prognosen
ny_X1450 <- X1450_kvt[
  X1450_kvt$Tidsinterval == "2026K3",
  "X1450",
  drop = FALSE
]

#forudsig den årlige realvækst
forudsig_X1450_2026K4 <- predict(
  model_X1450,
  newdata = ny_X1450
)

forudsig_X1450_2026K4

################################# NYE SVAR
summary(model_DI)
summary(model_DST)
summary(model_X1450)
forudsig_DI_2026K4
forudsig_DST_2026K4
forudsig_X1450_2026K4

###GRAF

#samler de to forudsigelser i et lille datasæt
prognose_2026K4 <- data.frame(
  Model = c(
    "DI's Forbrugertillidsindikator",
    "Danmarks Statistiks Forbrugertillidsindikator",
    "X1450"
  ),
  Realvaekst = c(
    as.numeric(forudsig_DI_2026K4),
    as.numeric(forudsig_DST_2026K4),
    as.numeric(forudsig_X1450_2026K4)
  )
)

#farver
farve_realvaekst <- "#1595D3"
farve_grid <- "#D9D9D9"

# Prognosegraf for 2026K4
ggplot(
  prognose_2026K4,
  aes(x = Model, y = Realvaekst)
) +
  geom_col(
    fill = farve_realvaekst,
    width = 0.38
  ) +
  geom_hline(
    yintercept = 0,
    colour = "#666666",
    linewidth = 0.8
  ) +
  geom_text(
    aes(
      label = paste0(
        format(
          round(Realvaekst, 2),
          nsmall = 2,
          decimal.mark = ",",
          trim = TRUE
        ),
        " %"
      ),
      vjust = ifelse(Realvaekst >= 0, -0.5, 1.2)
    ),
    colour = "#222222",
    size = 6,
    fontface = "bold"
  ) +
  scale_y_continuous(
    breaks = seq(-0.5, 1.25, by = 0.25),
    labels = function(x) paste0(
      format(
        x,
        decimal.mark = ",",
        nsmall = 1,
        trim = TRUE
      ),
      " %"
    )
  ) +
  coord_cartesian(ylim = c(-0.8, 1.4)) +
  labs(
    title = "Forudsagt årlig realvækst i privatforbruget, 4. kvartal 2026",
    subtitle = "Baseret på DI, Danmarks Statistik og indikatoren X1450",
    x = NULL,
    y = "Årlig realvækst",
    caption = paste0(
      "Kilde: Danmarks Statistik, Statistikbanken, NKN1: P.31 Privatforbrug,\n",
      "sæsonkorrigeret, 2020-priser, kædede værdier, mia. kr.\n",
      "DI-FTI er beregnet som gennemsnittet af fire udvalgte spørgsmål. ",
      "X1450 er beregnet som i OLA 3.\n",
      "DST-FTI er Danmarks Statistiks forbrugertillidsindikator. ",
      "Egne beregninger i R/RStudio."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 17,
      colour = "#222222",
      margin = margin(b = 7)
    ),
    plot.subtitle = element_text(
      size = 12,
      colour = "#444444",
      margin = margin(b = 18)
    ),
    axis.title.y = element_text(
      size = 12,
      colour = "#444444",
      margin = margin(r = 10)
    ),
    axis.text.y = element_text(
      size = 11,
      colour = "#444444"
    ),
    axis.text.x = element_text(
      size = 11,
      colour = "#333333",
      face = "bold",
      margin = margin(t = 8)
    ),
    panel.grid.major.y = element_line(
      colour = farve_grid,
      linewidth = 0.5
    ),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(
      size = 9,
      hjust = 0,
      colour = "#555555",
      lineheight = 1.15,
      margin = margin(t = 15)
    ),
    plot.margin = margin(
      t = 20,
      r = 25,
      b = 25,
      l = 20
    )
  )

#----- ----------------------------------------------
