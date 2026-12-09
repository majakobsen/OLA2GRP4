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
