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
