#OLA 2

# OPGAVE 1 – BYSTØRRELSE OG BOLIGPRISER – Linje 9
# OPGAVE 2 – PRIVATFORBRUG OG FORBRUGERTILLID – Linje 135
# OPGAVE 3 – FORUDSIGELSER OG RESIDUALER – Linje 901
# OPGAVE 4 – FORBRUGERTILLID OG FORBRUGSGRUPPER – Linje 1049
# OPGAVE 5 – REALVÆKST I FORBRUGET PÅ TVÆRS AF LANDE – Linje 1530

#Opgave 1

#Opgave 1.1 - Hent By-Indbygger data fra dkstat

library(dkstat)

BY_meta <- dst_meta(table = "BY3", lang = "da")

BY_meta_filters <- list(
  BYER = "*",
  FOLKARTAET = "Folketal",
  Tid = "2026"
) 

#Clean Data

BYdata <- dst_get_data(table = "BY3", query = BY_meta_filters, lang = "da")

BYdataU <- BYdata[!grepl("Uden fast bopæl", BYdata$BYER), ]

BYdataT <- BYdataU

View(BYdataT)

#Fjernede data 

BYdataM <- BYdata[grepl("Uden fast bopæl", BYdata$BYER), ]

BYdata0 <- BYdata[(BYdata$value == 0),]

View(BYdataM)
View(BYdata0)

#Opgave 1.2

#Opret en kategori variable

library("dplyr")

BYdataKat <- BYdataT %>%
  mutate(
    bykategori = case_when(
      value >= 250000 ~ "Storby",
      value >= 20000  ~ "Større by",
      value >= 5000   ~ "Mellemstor by",
      value > 200   ~ "Mindre by",
      value <= 200    ~ "Landsby / landdistrikt"
    )
  )

# Opgave 1.3

library(dplyr)

# Indlæs boligdata fra OLA 1
newhomes <- read.csv("https://gist.githubusercontent.com/ayki1000/03cdebe8d2d50a16ef6c2fcd4802c6fd/raw/a2f8319a3277cfb822af5eb0962b8e486818866d/boligsiden.csv")

# Fjern rækker med manglende værdier
newhomesny <- newhomes %>% filter(complete.cases(.))

# RENS Lav kolonner med tal om til numeriske værdier
newhomesny$pris <- as.numeric(gsub("[^0-9]", "", newhomesny$pris))
newhomesny$størrelse <- as.numeric(gsub("[^0-9]", "", newhomesny$størrelse))
newhomesny$kvmpris <- as.numeric(gsub("[^0-9]", "", newhomesny$kvmpris))
newhomesny$mdudg <- as.numeric(gsub("[^0-9]", "", newhomesny$mdudg))
newhomesny$grund <- as.numeric(gsub("[^0-9]", "", newhomesny$grund))
newhomesny$liggetid <- as.numeric(gsub("[^0-9]", "", newhomesny$liggetid))

# Omdøb BYER til by, inden kolonnen bruges
names(BYdataKat)[names(BYdataKat) == "BYER"] <- "by"

# Omdøb Value til Indbyggertal

names(BYdataKat)[names(BYdataKat) == "value"] <- "Indbyggertal"

# Fjern tal, bindestreger og mellemrum i starten
BYdataKat$by <- sub("^[0-9 -]+", "", BYdataKat$by)

# Fjern parentesen og alt efter den
BYdataKat$by <- sub("\\(.*", "", BYdataKat$by)

# brug små bogstaver i begge datasæt, så merge virker.
BYdataKat$by <- tolower(BYdataKat$by)
newhomesny$by <- tolower(newhomesny$by)

# Kombiner dobbelt byer til en

BYdataSamlet <- aggregate(
  Indbyggertal ~ by + bykategori,
  data = BYdataKat,
  FUN = sum
)

#Merge

samlet <- merge(BYdataSamlet, newhomesny,by = "by")

# Se resultatet
View(samlet)

# Opgave 1.4

library(ggplot2)

# Behold kun relevante kol
boligoversigt <- samlet %>%
  select(by, pris, kvmpris, bykategori)

View(boligoversigt)

# Beregn gennemsnit for hver bykategori
plotdata <- boligoversigt %>%
  group_by(bykategori) %>%
  summarise(gennemsnit_kvmpris = mean(kvmpris))

# Tegn søjlediagram

ggplot(plotdata, aes(bykategori, gennemsnit_kvmpris, fill = bykategori)) +
  geom_col(show.legend = TRUE) +
  labs(
    title = "Kvadratmeterpris efter bykategori",
    x = "Bykategori",
    y = "Kvadratmeterpris (1.000 kr.)"
  )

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

#

forventninger_kvt[
  forventninger_kvt$Tidsinterval == "2026K3",
  c("Tidsinterval", spoergsmaal[c(2, 4, 6, 7, 3, 5)])
]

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
print(summary(model_X1450))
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

#Opgave 2.4
#Helårsprognoser

hent_forbrug <- function(kvartaler) {
  privatforbrug$Privatforbrug[
    match(kvartaler, privatforbrug$Tidsinterval)
  ]
}

helårsprognose <- function(k4_vaekst) {
  forbrug_2025 <- sum(hent_forbrug(paste0("2025K", 1:4)))
  forbrug_2026_k1_k3 <- sum(hent_forbrug(paste0("2026K", 1:3)))
  
  # Anslå 2026K4 ud fra modellens K4-vækst
  forbrug_2026_k4 <- hent_forbrug("2025K4") *
    (1 + as.numeric(k4_vaekst) / 100)
  
  ((forbrug_2026_k1_k3 + forbrug_2026_k4) / forbrug_2025 - 1) * 100
}

c(
  DI = helårsprognose(forudsig_DI_2026K4),
  DST = helårsprognose(forudsig_DST_2026K4),
  X1450 = helårsprognose(forudsig_X1450_2026K4)
)

#----- ----------------------------------------------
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
      "2000K1", "2000K3",
      "2018K1", "2018K3",
      "2026K1", "2026K3"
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
  facet_wrap(~ Model, ncol = 3) +
  labs(
    title = "Residualer for DI-, DST- og X1450-modellerne",
    subtitle = "Hvert punkt repræsenterer ét kvartal",
    x = "Forudsagt årlig realvækst (%)",
    y = "Residual (procentpoint)",
    caption = "Kilde: DI, DST Egne beregninger på modellerne fra opgave 2."
  ) +
  theme_minimal()

# --------------------------------------------------
# OPGAVE 3.3 - RSS OG TSS
# --------------------------------------------------

# RSS: Summen af de kvadrerede residualer
RSS_DI <- sum(resultater_DI$Residual^2)

RSS_DST <- sum(resultater_DST$Residual^2)
RSS_X1450 <- sum(resultater_X1450$Residual^2)


# Beregn gennemsnittet af den faktiske realvækst
gennemsnit_DI <- mean(resultater_DI$Realvaekst)

gennemsnit_DST <- mean(resultater_DST$Realvaekst)


# TSS: Summen af de kvadrerede afvigelser fra gennemsnittet
TSS_DI <- sum(
  (resultater_DI$Realvaekst - gennemsnit_DI)^2
)

TSS_DST <- sum(
  (resultater_DST$Realvaekst - gennemsnit_DST)^2
)
gennemsnit_X1450 <- mean(resultater_X1450$Realvaekst)
TSS_X1450 <- sum(
  (resultater_X1450$Realvaekst - gennemsnit_X1450)^2
)


# Saml resultaterne i en tabel
RSS_TSS <- data.frame(
  Model = c("DI", "DST", "X1450"),
  RSS = c(RSS_DI, RSS_DST, RSS_X1450),
  TSS = c(TSS_DI, TSS_DST, TSS_X1450)
)

View(RSS_TSS)
print(RSS_TSS)


# --------------------------------------------------
# OPGAVE 3.4 - FORKLARINGSGRADEN
# --------------------------------------------------

# Ligningen for forklaringsgraden:
# R^2 = 1 - RSS / TSS

R2_DI <- 1 - RSS_DI / TSS_DI

R2_DST <- 1 - RSS_DST / TSS_DST
R2_X1450 <- 1 - RSS_X1450 / TSS_X1450

# Saml forklaringsgraden for alle tre modeller
forklaringsgrad <- data.frame(
  Model = c("DI", "DST", "X1450"),
  R2 = c(R2_DI, R2_DST, R2_X1450),
  Forklaringsgrad_pct = c(R2_DI, R2_DST, R2_X1450) * 100
)

View(forklaringsgrad)
print(forklaringsgrad)


# Kontrollér med R-squared fra modellernes summary
summary(model_DI)$r.squared
summary(model_DST)$r.squared
summary(model_X1450)$r.squared

# --------------------------------------------------
# OPGAVE 4.1
# --------------------------------------------------

#data prep
library(dkstat)

# Hent data i et separat objekt
forbrugertillid_raw <- dst_get_data(
  table = "FORV1",
  query = list(
    INDIKATOR = "Forbrugertillidsindikatoren",
    TID = "*"
  ),
  lang = "da",
  parse_dst_tid = FALSE
)

# Lav de to kolonner som på billedet
forbrugertillid <- data.frame(
  tid = forbrugertillid_raw$TID,
  ftillid = forbrugertillid_raw$value
)

# Vælg perioden og sortér månederne
forbrugertillid <- forbrugertillid[
  forbrugertillid$tid >= "1996M01" &
    forbrugertillid$tid <= "2026M11",
]

forbrugertillid <- forbrugertillid[
  order(forbrugertillid$tid),
]

rownames(forbrugertillid) <- NULL


View(forbrugertillid)

#Lav til kvartaler
forbrugertillid$ftillid <- as.numeric(forbrugertillid$ftillid)

ftillid <- ts(forbrugertillid$ftillid,
              start = c(1996, 1),
              frequency = 12)

ftillid_kvartal <- aggregate(ftillid,
                             nfrequency = 4,
                             FUN = mean)
ftillid_kvartal

#graf 
plot(ftillid_kvartal,
     type = "l",
     main = "Forbrugertillid i Danmark",
     xlab = "År",
     ylab = "Forbrugertillidsindikator")

abline(h = 0, lty = 2)

#Over 0 → forbrugerne er samlet set mere positive/optimistiske.
#Under 0 → forbrugerne er samlet set mere negative/pessimistiske.

# --------------------------------------------------
# OPGAVE 4.2
# --------------------------------------------------

#data prep
library(dkstat)

spg_raw <- dst_get_data(
  table = "FORV1",
  query = list(
    INDIKATOR = "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
    TID = "*"
  ),
  lang = "da",
  parse_dst_tid = FALSE
)

spg <- data.frame(
  tid = spg_raw$TID,
  spg = spg_raw$value
)

# Vælg perioden og sortér månederne
spg <- spg[
  spg$tid >= "2000M01" &
    spg$tid <= "2026M11",
]

spg <- spg[order(spg$tid), ]
rownames(spg) <- NULL

View(spg)

colnames(spg) <- c("tid", "spg")

spg$spg <- as.numeric(spg$spg)

spg_ts <- ts(spg$spg,
             start = c(2000, 1),
             frequency = 12)

spg_kvartal <- aggregate(spg_ts,
                         nfrequency = 4,
                         FUN = mean)

spg_kvartal

View(spg_kvartal)

fil2 <- file.path(getwd(), "spg_kvartal.csv")
write.csv2(spg_kvartal, file = fil2, row.names = FALSE)

mean(spg_kvartal)

#Graf til spg

#--------------
library(ggplot2)

# Klargør kvartalstal til grafen
graf_data <- data.frame(
  aar = as.numeric(time(spg_kvartal)),
  nettotal = as.numeric(spg_kvartal)
)

gennemsnit <- mean(graf_data$nettotal, na.rm = TRUE)
lavpunkt <- graf_data[which.min(graf_data$nettotal), ]

# Dansk talformat
tal <- function(x) {
  formatC(x, format = "f", digits = 1, decimal.mark = ",")
}

lavpunkt_kvartal <- round((lavpunkt$aar %% 1) * 4) + 1
lavpunkt_tekst <- paste0(
  floor(lavpunkt$aar), "K", lavpunkt_kvartal,
  ": ", tal(lavpunkt$nettotal)
)

graf <- ggplot(graf_data, aes(x = aar, y = nettotal)) +
  
  # Nullinje
  geom_hline(
    yintercept = 0,
    colour = "#727B87",
    linewidth = 0.6
  ) +
  
  # Gennemsnit
  geom_hline(
    yintercept = gennemsnit,
    colour = "#D97706",
    linetype = "dashed",
    linewidth = 0.8
  ) +
  
  # Kvartalernes udvikling
  geom_line(
    colour = "#173B60",
    linewidth = 1.1
  ) +
  
  # Fremhæv lavpunkt
  geom_point(
    data = lavpunkt,
    colour = "#D97706",
    size = 3.5
  ) +
  geom_text(
    data = lavpunkt,
    aes(label = lavpunkt_tekst),
    vjust = 2,
    colour = "#D97706",
    fontface = "bold",
    size = 4.5
  ) +
  
  # Forklarende tekst
  annotate(
    "text",
    x = 2000, y = 0,
    label = "Balance mellem køb nu og vent",
    hjust = 0, vjust = -0.8,
    colour = "#596270",
    size = 4
  ) +
  annotate(
    "label",
    x = 2013, y = gennemsnit,
    label = paste0("Gennemsnit: ", tal(gennemsnit)),
    colour = "#D97706",
    fill = "white",
    fontface = "bold",
    size = 2.2
  ) +
  
  # Årstal og lodrette gitterlinjer hvert femte år
  scale_x_continuous(
    breaks = seq(2000, 2025, by = 5),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_y_continuous(
    limits = c(-50, 5),
    breaks = seq(-50, 0, 10)
  ) +
  
  labs(
    title = "Forbrugerne hælder mod at vente med større køb",
    subtitle = "Kvartalsvise nettotal | 2000K1–2026K3",
    x = NULL,
    y = "Nettotal",
    caption = paste0(
      "Kilde: Danmarks Statistik, FORV1. ",
      "Kvartalstal er gennemsnit af månedlige nettotal."
    )
  ) +
  
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 21,
      colour = "#173B60"
    ),
    plot.subtitle = element_text(
      size = 13,
      colour = "#596270",
      margin = margin(b = 18)
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      colour = "#E0E0E0",
      linewidth = 0.4
    ),
    panel.grid.major.y = element_line(
      colour = "#E8ECF0"
    ),
    plot.caption = element_text(
      hjust = 0,
      size = 10,
      colour = "#596270",
      margin = margin(t = 15)
    ),
    plot.margin = margin(20, 25, 15, 15)
  )

graf
#--
# Gem i høj opløsning til din slide
ggsave(
  "spg_graf.png",
  plot = graf,
  width = 13,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)
#--


# Fra 1. kvartal 2000 til 3. kvartal 2026 er det gennemsnitlige 
# nettotal ca. -10,8. Det negative gennemsnit indikerer, at svarene 
# over perioden samlet set har hældt mere i retning af, at det ikke 
# er fordelagtigt at anskaffe større forbrugsgoder på det pågældende 
# tidspunkt. Resultatet skal dog fortolkes med forsigtighed, da -10,8 
# ikke er et svar, respondenterne selv kan vælge, men et gennemsnit 
# af nettotallene over perioden. Et enkelt gennemsnit skjuler desuden 
# store forskelle mellem kvartalerne. 

# --------------------------------------------------
# OPGAVE 4.3
# --------------------------------------------------

# Henter husholdningernes forbrug med kategorier i kolonner.
# Installer om nødvendigt pakkerne først:
# install.packages(c("dkstat", "tidyr", "tidyselect"))

library(dkstat)

# Henter metadata
forbrug_meta <- dst_meta(table = "NKHC021", lang = "da")
names(forbrug_meta$values) <- toupper(names(forbrug_meta$values))

# Vælger alle formål og tidspunkter
forbrug_filter <- setNames(
  rep(list("*"), length(forbrug_meta$values)),
  names(forbrug_meta$values)
)

# Finder filterteksterne ud fra koderne i metadata
pris <- forbrug_meta$values[["PRISENHED"]]
saeson <- forbrug_meta$values[["SÆSON"]]

pris_tekst <- pris$text[pris$id == "LKV"]

saeson_tekst <- saeson$text[saeson$id == "Y"]

forbrug_filter[["PRISENHED"]] <- pris_tekst
forbrug_filter[["SÆSON"]] <- saeson_tekst

# Henter data og beholder kvartaler som tekst
forbrug <- dst_get_data(
  table = "NKHC021",
  query = forbrug_filter,
  lang = "da",
  parse_dst_tid = FALSE
)

# Beholder 2019K1 og frem
forbrug <- forbrug[!is.na(forbrug$TID) & forbrug$TID >= "2019K1", ]

# Finder kolonnen med forbrugskategorier
kategori <- setdiff(
  names(forbrug),
  c("TID", "PRISENHED", "SÆSON", "value")
)

# Hver kategori bliver en kolonne, og hvert kvartal bliver en række
forbrug_bred <- tidyr::pivot_wider(
  forbrug,
  id_cols = TID,
  names_from = tidyselect::all_of(kategori),
  values_from = value
)

# Sorterer efter kvartal og viser resultatet
forbrug_bred <- forbrug_bred[order(forbrug_bred$TID), ]
View(forbrug_bred)

fil <- file.path(getwd(), "forbrug_bred.csv")
write.csv2(forbrug_bred, file = fil, row.names = FALSE)

print(fil)
file.exists(fil)

# --------------------------------------------------
# OPGAVE 4.3 - FORBRUG I 2025
# --------------------------------------------------

# Vælger de fire kvartaler i 2025
forbrug_2025 <- forbrug_bred[
  forbrug_bred$TID >= "2025K1" &
    forbrug_bred$TID <= "2025K4",
]

View(forbrug_2025)


# Finder gennemsnittet for hver af de 15 forbrugsgrupper
gns_2025 <- colMeans(
  forbrug_2025[, -1],
  na.rm = TRUE
)


# Sorterer fra højeste til laveste forbrug
gns_2025 <- sort(
  gns_2025,
  decreasing = TRUE
)

gns_2025

# Finder 2020K1
forbrug_2020K1 <- forbrug_bred[
  forbrug_bred$TID == "2020K1",
]

# Finder 2026K1
forbrug_2026K1 <- forbrug_bred[
  forbrug_bred$TID == "2026K1",
]

# Finder stigningen
stigning <- forbrug_2026K1[, -1] - forbrug_2020K1[, -1]

# Sorterer så den største stigning står øverst
sort(unlist(stigning), decreasing = TRUE)

# --------------------------------------------------
# OPGAVE 4.4 - FORBRUGERTILLID
# --------------------------------------------------


library(dkstat)
library(stats)


# Henter metadata
fti_meta <- dst_meta(
  table = "FORV1",
  lang = "da"
)

names(fti_meta$values) <- toupper(names(fti_meta$values))


#
# VÆLGER DE 5 INDIKATORER VI SKAL BRUGE
#

fti_filter <- rep(list("*"), length(fti_meta$values))
names(fti_filter) <- names(fti_meta$values)

fti_filter[["INDIKATOR"]] <- c(
  "Forbrugertillidsindikatoren",
  "Familiens økonomiske situation i dag, sammenlignet med for et år siden",
  "Danmarks økonomiske situation i dag, sammenlignet med for et år siden",
  "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
  "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
)


#
# HENTER DATA
#

fti <- dst_get_data(
  table = "FORV1",
  query = fti_filter,
  lang = "da",
  parse_dst_tid = FALSE
)


# Beholder kun 2000 og frem
fti <- fti[
  fti$TID >= "2000M01",
]


#
# LAVER MÅNEDER TIL KVARTALER
#

fti$aar <- as.numeric(substr(fti$TID, 1, 4))

fti$maaned <- as.numeric(substr(fti$TID, 6, 7))

fti$kvartal <- ceiling(
  fti$maaned / 3
)

fti$TID_kvt <- paste0(
  fti$aar,
  "K",
  fti$kvartal
)


# Finder gennemsnittet af de 3 måneder i hvert kvartal
fti_kvt <- aggregate(
  value ~ TID_kvt + INDIKATOR,
  data = fti,
  FUN = mean,
  na.rm = TRUE
)


#
# LAVER INDIKATORERNE TIL KOLONNER
#

fti_bred <- reshape(
  fti_kvt,
  idvar = "TID_kvt",
  timevar = "INDIKATOR",
  direction = "wide"
)

fti_bred <- fti_bred[
  order(fti_bred$TID_kvt),
]

#
# Ser resultatet
#
View(fti_bred)

names(fti_bred)

#
# GIVER KOLONNERNE SIMPLE NAVNE
#

names(fti_bred) <- c(
  "TID",
  "DST_FTI",
  "F10",
  "F2",
  "F4",
  "F9"
)


#
# BEREGNER DI'S FORBRUGERTILLIDSINDIKATOR
#

fti_bred$DI_FTI <- rowMeans(
  fti_bred[, c("F2", "F4", "F9", "F10")],
  na.rm = TRUE
)

# Genbrug X1450, som er beregnet efter samme metode som i OLA 3.
fti_bred <- merge(
  fti_bred,
  X1450_kvt,
  by.x = "TID",
  by.y = "Tidsinterval"
)

#
# Beholder kun det vi skal bruge til regressionerne
#
fti_bred <- fti_bred[, c(
  "TID",
  "DST_FTI",
  "DI_FTI",
  "X1450"
)]

View(fti_bred)

#
# SAMLER FORBRUG OG FORBRUGERTILLID
#

data_44 <- merge(
  forbrug_bred,
  fti_bred,
  by = "TID"
)

#
# Sorterer efter kvartal
#

data_44 <- data_44[
  order(data_44$TID),
]

View(data_44)

forbrugsgrupper <- setdiff(
  names(data_44),
  c("TID", "DST_FTI", "DI_FTI", "X1450")
)

forbrugsgrupper
length(forbrugsgrupper)

#
# Fjerner CPT i alt
#

forbrugsgrupper <- setdiff(
  names(data_44),
  c("TID", "DST_FTI", "DI_FTI", "X1450", "CPT I alt")
)

forbrugsgrupper
length(forbrugsgrupper)

#
# Regressioner med DST for hver forbrugsgruppe
#

summary_DST <- list()

for (gruppe in forbrugsgrupper) {
  
  model <- lm(
    data_44[[gruppe]] ~ data_44$DST_FTI
  )
  
  summary_DST[[gruppe]] <- summary(model)
}


#
# Regressioner med DI for hver forbrugsgruppe
#

summary_DI <- list()

for (gruppe in forbrugsgrupper) {
  
  model <- lm(
    data_44[[gruppe]] ~ data_44$DI_FTI
  )
  
  summary_DI[[gruppe]] <- summary(model)
}

# 15 REGRESSIONER MED X1450
summary_X1450 <- list()

for (gruppe in forbrugsgrupper) {
  model <- lm(
    data_44[[gruppe]] ~ data_44$X1450
  )
  summary_X1450[[gruppe]] <- summary(model)
}


# Tjekker antal
length(summary_DST)
length(summary_DI)
length(summary_X1450)

#
# HENTER R-SQUARED FOR ALLE REGRESSIONER
#

# Tomme vektorer
r2_DST <- c()
r2_DI <- c()
r2_X1450 <- c()


# Henter R-squared fra hver regression
for (gruppe in forbrugsgrupper) {
  
  r2_DST[gruppe] <- summary_DST[[gruppe]]$r.squared
  
  r2_DI[gruppe] <- summary_DI[[gruppe]]$r.squared
  r2_X1450[gruppe] <- summary_X1450[[gruppe]]$r.squared
}


# Samler resultaterne
r2_resultater <- data.frame(
  Forbrugsgruppe = forbrugsgrupper,
  DST = r2_DST,
  DI = r2_DI,
  X1450 = r2_X1450
)

View(r2_resultater)

#
# HENTER P-VÆRDIER
#

p_DST <- c()
p_DI <- c()
p_X1450 <- c()

for (gruppe in forbrugsgrupper) {
  
  p_DST[gruppe] <- summary_DST[[gruppe]]$coefficients[2, 4]
  
  p_DI[gruppe] <- summary_DI[[gruppe]]$coefficients[2, 4]
  p_X1450[gruppe] <- summary_X1450[[gruppe]]$coefficients[2, 4]
}


# Tilføjer dem til vores resultattabel
r2_resultater$p_DST <- p_DST
r2_resultater$p_DI <- p_DI
r2_resultater$p_X1450 <- p_X1450

View(r2_resultater)

# -------------
# Opgave 5.1
#--------------

library(restatapi)
library(dplyr)
library(tidyr)

# 1. Hent sæson- og kalenderkorrigeret realt husholdningsforbrug
forbrug <- get_eurostat_data(
  id = "namq_10_fcs",
  filters = list(
    geo = c("DK", "BE", "NL", "SE", "AT", "DE", "FR", "IT", "ES"),
    na_item = "P31_S14",
    unit = "CLV20_MNAC",
    s_adj = "SCA"
  ),
  select_freq = "Q",
  date_filter = "1999-01-01:2026-11-30",
  name = FALSE,
  stringsAsFactors = FALSE
)

# 2. Lav en tabel med alle kvartaler for hvert land

kvartaler <- sort(unique(as.character(forbrug$time)))

forbrug_komplet <- forbrug |>
  select(geo, time, values) |>
  mutate(time = as.character(time)) |>
  complete(
    geo = c("DK", "BE", "NL", "SE", "AT", "DE", "FR", "IT", "ES"),
    time = kvartaler
  )

# 3. Beregn væksten i forhold til samme kvartal året før
realvaekst <- forbrug_komplet |>
  arrange(geo, time) |>
  group_by(geo) |>
  mutate(
    realvaekst_pct = 100 * (values / lag(values, 4) - 1)
  ) |>
  filter(time >= "2000-Q1", time <= "2026-Q3")

# 4. Vis resultatet med én kolonne pr. land
realvaekst_tabel <- realvaekst |>
  select(time, geo, realvaekst_pct) |>
  pivot_wider(
    names_from = geo,
    values_from = realvaekst_pct
  ) |>
  arrange(time) |>
  select(time, DK, BE, NL, SE, AT, DE, FR, IT, ES) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

View(realvaekst_tabel)

# -------------
# Opgave 5.2
#--------------

lande <- c(
  DK = "Danmark",
  BE = "Belgien",
  NL = "Holland",
  SE = "Sverige",
  AT = "Østrig",
  DE = "Tyskland",
  FR = "Frankrig",
  IT = "Italien",
  ES = "Spanien"
)

gennemsnit_pr_land <- realvaekst |>
  group_by(geo) |>
  summarise(
    gennemsnit_pct = mean(realvaekst_pct),
    .groups = "drop"
  ) |>
  mutate(land = unname(lande[geo])) |>
  select(land, gennemsnit_pct) |>
  arrange(desc(gennemsnit_pct)) |>
  mutate(gennemsnit_pct = round(gennemsnit_pct, 2))

View(gennemsnit_pr_land)
print(gennemsnit_pr_land)

# -------------
# Opgave 5.3
#--------------

corona_sammenligning <- realvaekst |>
  filter(time >= "2000-Q1", time <= "2026-Q3") |>
  mutate(
    corona = time >= "2020-Q1" & time <= "2022-Q4"
  ) |>
  group_by(geo) |>
  summarise(
    med_corona = mean(realvaekst_pct),
    uden_corona = mean(realvaekst_pct[!corona]),
  ) |>
  mutate(
    land = geo,
    forskel_pctpoint = med_corona - uden_corona,
  ) |>
  select(
    land, med_corona, uden_corona,
    forskel_pctpoint
  ) 

# Vis tabellen med to decimaler
corona_tabel <- corona_sammenligning |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

View(corona_tabel)
print(corona_tabel)

# -------------
# Opgave 5.4
#--------------

effekt_corona <- realvaekst |>
  filter(time >= "2020-Q1", time <= "2026-Q3") |>
  group_by(geo) |>
  summarise(
    gennemsnit_pct = mean(realvaekst_pct),
  ) |>
  mutate(land = geo) |>
  select(land, gennemsnit_pct) |>
  arrange(gennemsnit_pct)

print(effekt_corona)

ggplot(effekt_corona, aes(x = lande, y = gennemsnit_pct)) + geom_col(fill="#2563EB") +
  labs(
    x = "Land",
    y = "Gennemsnitlig realvækst %",
    title = "Gennemsnitlig stigning i realvækst i perioden 2020 til 2026",
    subtitle = "Spanien i stor vækst",
    caption = "Kilde: Egen beregnet realvækst i procent, ud fra EuroStat Namq_10"
  )
