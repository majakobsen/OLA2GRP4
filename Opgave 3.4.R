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
