# =============================================================================
# OLA 3: Opgave 2 – Principal Component Analysis
# =============================================================================
# OBS: kør først "OLA 3, opg. 1.R". Scriptet bruger objekter derfra (fx y, df_kvartal, col_names,
# samlet_indikator_forbrug og kombinationer).

#### --- Opgave 2.1: PCA regression --- ####
# Lav en PCA regression på jeres data fra opgave 1, hvor Y er jeres årlige realvækst i
# husholdningernes forbrugsudgift og X er alle de 12 spørgsmål fra DST’s
# forbrugerforventningsundersøgelsen.


# Step 1: Pakke
#Vi bruger pls til PCR
library(pls)
source("OLA 3, opg. 1.R")

# Step 2: Data
#X er de 11 spørgsmål fra opgave 1 uden 2026K3. Y er realvæksten
df_pcr <- data.frame(realvaekst = y, df_kvartal[ , col_names])
dim(df_pcr)   #106 rækker og 12 kolonner

# Step 3: Almindelig regression (OLS)
#Trin 1: almindelig regression på alle 11 spørgsmål. Det er her problemet viser sig
summary(lm(realvaekst ~ ., data = df_pcr))
#R² er 0,586, men mange spørgsmål er ikke signifikante, og nogle har mærkelige fortegn

# Step 4: Korrelationer mellem spørgsmålene
#Korrelationer mellem spørgsmålene: mange er tæt på 1
kor <- cor(df_pcr[, -1])
kor[upper.tri(kor, diag = TRUE)] <- NA
par_idx <- which(!is.na(kor), arr.ind = TRUE)
kor_par <- data.frame(spm1 = rownames(kor)[par_idx[, 1]],
                      spm2 = colnames(kor)[par_idx[, 2]],
                      r    = round(kor[par_idx], 2))
head(kor_par[order(-abs(kor_par$r)), ], 10)

# Step 5: PCA
#Trin 2: PCA, kun på X. scale. = TRUE, så store tal ikke vinder bare fordi de er store
pca_model <- prcomp(df_pcr[, -1], scale. = TRUE)
summary(pca_model)   #to komponenter forklarer ca. 73 % af X

# Step 6: PCR og cross validation
#Trin 3: PCR. Cross validation vælger antal komponenter
set.seed(1)   #så CV giver det samme resultat hver gang
pcr_model <- pcr(realvaekst ~ ., data = df_pcr, scale = TRUE, validation = "CV")
summary(pcr_model)   #fejlen falder til ca. 2,10 ved to komponenter
validationplot(pcr_model, val.type = "RMSEP")

#### --- Opgave 2.2: De vigtigste indikatorer --- ####
# Hvilke 3 spørgsmål i forbrugerforventningsundersøgelsen har de højeste vægte? Diskutér om
# spørgsmålene giver analytisk mening.

# Step 1: PCA-vægte
#Trin 4: vægte for hvert spørgsmål
round(pca_model$rotation[, 1:2], 2)

#PC1-vægte: kvadreret loading, sum = 1
vaegt_PC1 <- pcr_model$loadings[, 1]^2
sum(vaegt_PC1)   #skal give 1
sort(vaegt_PC1, decreasing = TRUE)   #F2, F10 og F3 har de største

# Step 2: Standardiserede regressionsvægte og figur
#Opgave 2.2: standardiserede regressionsvægte fra PCR med to komponenter
library(ggplot2)

df_vaegte <- data.frame(
  spoergsmaal = names(coef(pcr_model, ncomp = 2)[, 1, 1]),
  vaegt = as.numeric(coef(pcr_model, ncomp = 2)[, 1, 1])
)

#Sorteret så den største står øverst
df_vaegte <- df_vaegte[order(df_vaegte$vaegt), ]
df_vaegte$spoergsmaal <- factor(df_vaegte$spoergsmaal, levels = df_vaegte$spoergsmaal)

ggplot(df_vaegte, aes(x = vaegt, y = spoergsmaal)) +
  geom_col(fill = "#FF4FA3") +
  geom_text(aes(label = round(vaegt, 2),
                hjust = ifelse(vaegt > 0, 1.2, 1.2),
                colour = vaegt > 0)) +
  scale_colour_manual(values = c("TRUE" = "white", "FALSE" = "black"), guide = "none") +
  labs(title = "Hvilke spørgsmål vejer mest i regressionen?",
       x = "Vægt (standardiseret regressionskoefficient)", y = NULL,
       caption = "F7, F13 og F12 vejer tungest. Kilde: Danmarks Statistik, FORV1") +
  theme_classic()
ggsave("Materiale/regressionsvaegte.png", width = 6.3, height = 4, dpi = 300)


#### --- Opgave 2.3: Forudsig forbruget --- ####
# Med afsæt i jeres vægte fra opgave 2.1 skal I beregne den årlige realækst i husholdningernes
# forbrugsudgift for 3. kvartal 2025. Hvad er årsagen til I ikke helt tror på jeres beregnede årlige
# realækst i husholdningernes forbrugsudgift for 3. kvartal 2025? Hvad skyldes det underlige resultat?


# Step 1: Bud på 2025K3
#Modellen med to komponenter forudsiger 2025K3 (række 103). Modellen har set det kvartal
x_2025K3 <- df_kvartal[103, col_names]
df_kvartal[103, 1]                                   #skal vise 2025K3
predict(pcr_model, newdata = x_2025K3, ncomp = 2)    #modellens bud
df_pcr$realvaekst[103]                               #det faktiske tal

# Step 2: Ægte prognose
#Ægte prognose: træn kun til og med 2025K2 (række 102)
pcr_til_2025K2 <- pcr(realvaekst ~ ., data = df_pcr[1:102, ], scale = TRUE)
predict(pcr_til_2025K2, newdata = x_2025K3, ncomp = 2)

# Step 3: 2026K3
#2026K3: tillid findes, men forbrug er endnu ikke udgivet
x_2026K3 <- df_kvartal[107, col_names]
df_kvartal[107, 1]                                   #skal vise 2026K3
predict(pcr_model, newdata = x_2026K3, ncomp = 2)

# Step 4: Er 0,07 mærkeligt?
#Er 0,07 mærkeligt? Vi sammenligner med normal vækst og fejlen
mean(df_pcr$realvaekst)                              #normal vækst
bud <- as.numeric(predict(pcr_model, newdata = x_2025K3, ncomp = 2))
df_pcr$realvaekst[103] - bud                         #fejlen, sammenlign med RMSEP på ca. 2,1
round(rbind(x_2025K3, gennemsnit = colMeans(df_pcr[, -1])), 1)

# Step 5: Vægte og håndregning
#Modellens vægte omregnet til vækst pr. nettotalpoint, og et regnestykke i hånden
koef      <- as.vector(coef(pcr_model, ncomp = 2))
gns_x     <- colMeans(df_pcr[, -1])
sd_x      <- apply(df_pcr[, -1], 2, sd)
vaegte_DI <- koef / sd_x
names(vaegte_DI) <- col_names
round(sort(vaegte_DI, decreasing = TRUE), 3)

bud_manuelt <- mean(df_pcr$realvaekst) + sum(koef * (as.numeric(x_2025K3) - gns_x) / sd_x)
bud_manuelt   #skal give 0,0697

# Step 6: Bidrag til prognosen
#Hvem trækker prognosen ned og op? Negative tal trækker ned
bidrag <- vaegte_DI * (as.numeric(x_2025K3) - gns_x)
round(sort(bidrag), 2)
mean(df_pcr$realvaekst) + sum(bidrag)   #skal give 0,07


#### --- Opgave 2.4: Forudsigelser fra DI --- ####
# Hvad forventede DI den årlige realvækst i husholdningernes forbrugsudgift er i 2016? (se artiklen:
# “Forbruget fortsætter fremgangen i 2016”) Hvad endte den årlige realvækst i husholdningernes
# forbrugsudgift med reelt at være?


# Step 1: Realvæksten i 2016
#Gennemsnittet af de fire kvartaler i 2016 (række 65-68)
mean(df_pcr$realvaekst[65:68])

