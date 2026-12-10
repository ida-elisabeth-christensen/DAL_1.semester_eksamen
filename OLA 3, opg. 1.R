# =============================================================================
# OLA 3: Opgave 1 – Den bedste forbrugertillidsindikator
# =============================================================================

#Scriptet henter data, laver alle beregningerne og laver figurerne til rapporten

#### --- Opgave 1.1: Kombinationsalgoritme i R --- ####
# Lav alle kombinationer af de 12 spørgsmål i forbrugerundersøgelsen af DST. I skal bruge data fra 1.
# kvartal 2000 til og med 3. kvartal 2025.


# Step 1: Pakke
#Vi bruger dkstat til at hente data fra Danmarks Statistik
library(dkstat)

# Step 2: Metadata og hent alle indikatorer
#Forbrugertilliden (FORV1) kommer månedligt, så den skal laves om til kvartaler
forv_meta <- dst_meta(table = "FORV1", lang = "da")

#Vi henter alle indikatorer og alle måneder
FTIALLEINDI <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = "*", Tid = "*"),
  meta_data = forv_meta,
  lang = "da"
)

# Step 3: Fjern F1 og F11 og afgræns perioden
#F1 er den samlede indikator, og F11 stopper i april 2025, så de tager vi ud
#Vi tager kun måneder fra 2000 og frem, og kun til og med september 2026 (fulde kvartaler)
FTIALLEINDI_11_spg <- FTIALLEINDI[!grepl("^F11|^F1 ", FTIALLEINDI$INDIKATOR), ]
FTIALLEINDI_11_spg <- FTIALLEINDI_11_spg[FTIALLEINDI_11_spg$TID >= as.Date("2000-01-01") &
                                           FTIALLEINDI_11_spg$TID < as.Date("2026-10-01"), ]

# Step 4: Fra måneder til kvartaler
#Vi laver måneder om til kvartaler
#Første måned i hvert kvartal bruges til navnet, fx 2000K1
maaneder <- sort(unique(FTIALLEINDI_11_spg$TID))
foerste_maaned <- maaneder[seq(1, length(maaneder), by = 3)]

df_kvartal <- data.frame(kvartal = paste0(format(foerste_maaned, "%Y"), "K",
                                          (as.numeric(format(foerste_maaned, "%m")) - 1) %/% 3 + 1))

#Hvert spørgsmål får sin egen kolonne. Gennemsnittet af tre måneder giver kvartalet
for (i in unique(FTIALLEINDI_11_spg$INDIKATOR)) {
  df_spm <- FTIALLEINDI_11_spg[FTIALLEINDI_11_spg$INDIKATOR == i, ]
  df_spm <- df_spm[order(df_spm$TID), ]
  df_kvartal[[i]] <- colMeans(matrix(df_spm$value, nrow = 3))
}

#Kortere navne: "F2 Familiens økonomiske ..." bliver til "F2"
names(df_kvartal) <- c("kvartal", sub(" .*", "", names(df_kvartal)[-1]))

# Step 5: Rækkefølgen på spørgsmålene
#Rækkefølgen her bestemmer navnene på kombinationerne (fx F4.F9.F7.F10.F12.F13)
col_names <- c("F2", "F3", "F4", "F5", "F9", "F6", "F7", "F8", "F10", "F12", "F13")
df_kvartal <- df_kvartal[, c("kvartal", col_names)]
dim(df_kvartal)   #107 rækker og 12 kolonner

# Step 6: Vend fortegn på F6 og F8
#F6 og F8 vendes, så en høj værdi altid er godt for forbruget
#F7 vendes ikke. Kør kun disse to linjer én gang, ellers vender de tilbage
df_kvartal$F6 <- df_kvartal$F6 * -1
df_kvartal$F8 <- df_kvartal$F8 * -1

# Step 7: Alle kombinationer
#Alle kombinationer af de 11 spørgsmål: 2^11 - 1 = 2047
kombi_index <- unlist(lapply(1:11, function(k) combn(11, k, simplify = FALSE)), recursive = FALSE)
length(kombi_index)   #skal give 2047

X_kvartal <- as.matrix(df_kvartal[, col_names])   #107 kvartaler og 11 spørgsmål

#Hver kombination er gennemsnittet af de spørgsmål, der er med i den
samlet_indikator_df_combi <- as.data.frame(
  sapply(kombi_index, function(idx) rowMeans(X_kvartal[, idx, drop = FALSE]))
)

#Navnet viser hvilke spørgsmål der er med, fx F4.F9.F7.F10.F12.F13
names(samlet_indikator_df_combi) <- sapply(kombi_index, function(idx) paste(col_names[idx], collapse = "."))
dim(samlet_indikator_df_combi)   #skal være 107 x 2047

# Step 8: Kontrol
#Kontrol: vinderen udregnet direkte skal give det samme
all.equal(unname(rowMeans(df_kvartal[, c("F4", "F9", "F7", "F10", "F12", "F13")])),
          samlet_indikator_df_combi[["F4.F9.F7.F10.F12.F13"]])


#### --- Opgave 1.2: R² og forbrugertillidsindikatorer --- ####
# Hvad er R2 for den indikatorer, der bedst forklarer variationen i den kvartalsvise årlige realvækst
# i husholdningernes forbrugsudgift? Diskutér om denne indikator er bedre end DI’s
# forbrugertillidsindikator. (Hint: se jeres besvarelse af opgave 2 i OLA2 og opstil en tabel, der
# sammenligner de to indikatorer)


# Step 1: Hent forbruget fra NKH1
#Y er årlig realvækst i husholdningernes forbrugsudgift
nkh1_meta <- dst_meta(table = "NKH1", lang = "da")
df_forbrug <- dst_get_data(table = "NKH1",
                           TRANSAKT = "P.31 Husholdningernes forbrugsudgifter",
                           PRISENHED = "2020-priser, kædede værdier",
                           SÆSON = "Sæsonkorrigeret",
                           Tid = "*", meta_data = nkh1_meta, lang = "da")
df_forbrug <- df_forbrug[order(df_forbrug$TID), ]

# Step 2: Årlig realvækst
#Forbruget laves om til en tidsserie. Væksten er i forhold til samme kvartal året før
ts_forbrug <- ts(df_forbrug$value, start = c(1990, 1), frequency = 4)
vaekst <- (exp(diff(log(as.numeric(ts_forbrug)), lag = 4)) - 1) * 100
ts_realvaekst <- window(ts(vaekst, start = c(1991, 1), frequency = 4), start = c(2000, 1))

df_vaekst_kvartal <- data.frame(kvartal = as.numeric(time(ts_realvaekst)),
                                realvaekst = as.numeric(ts_realvaekst))

# Step 3: Saml y og indikatorerne
#Y har 106 kvartaler. X har 107, så 2026K3 tages ud, fordi der ingen vækst er endnu
y <- df_vaekst_kvartal$realvaekst
samlet_indikator_forbrug <- cbind(df_vaekst_kvartal, samlet_indikator_df_combi)
kombinationer <- names(samlet_indikator_df_combi)

# Step 4: Én regression pr. kombination
#En regression pr. kombination: væksten forklaret af kombinationens gennemsnit
modeller <- lapply(kombinationer, function(k) lm(y ~ samlet_indikator_forbrug[[k]]))

df_r2 <- data.frame(kombination = kombinationer,
                    r2     = sapply(modeller, function(m) summary(m)$r.squared),
                    adj_r2 = sapply(modeller, function(m) summary(m)$adj.r.squared),
                    RSS    = sapply(modeller, function(m) sum(resid(m)^2)))

#Top 10 efter R²
head(df_r2[order(-df_r2$r2), ], 10)

# Step 5: Sammenligning med DI-FTI
#Vores bedste indikator og DI-FTI
x_vores <- samlet_indikator_forbrug[["F4.F9.F7.F10.F12.F13"]]
x_di    <- samlet_indikator_forbrug[["F2.F4.F9.F10"]]

bedste <- df_r2[which.max(df_r2$r2), ]
di     <- df_r2[df_r2$kombination == "F2.F4.F9.F10", ]
bedste$kombination   #skal være F4.F9.F7.F10.F12.F13

df_sammenligning <- data.frame(
  indikator   = c("Vores bedste", "DI-FTI"),
  kombination = c(bedste$kombination, di$kombination),
  r2          = c(bedste$r2, di$r2),
  RSS         = c(bedste$RSS, di$RSS),
  korrelation = c(cor(x_vores, y), cor(x_di, y))
)
df_sammenligning
df_sammenligning$korrelation^2   #med én forklarende variabel er R² lig korrelationen i anden

# Step 6: Figur 1: tre linjer
#Figur 1: faktisk vækst og de to indikatorers gæt
kvartal <- df_vaekst_kvartal$kvartal

png("Materiale/tre_linjer.png", width = 6.3, height = 4, units = "in", res = 300)
par(mar = c(4.5, 4.5, 4.5, 1))
plot(kvartal, y, type = "l", lwd = 2.5, col = "grey70",
     xlab = "År", ylab = "Årlig realvækst, pct.",
     main = "Indikatorerne følger faldene i 2009 og 2022-23,\nmen rammer ikke toppene i 2005 og 2021",
     cex.main = 0.95)
abline(h = 0, lty = 3)
lines(kvartal, fitted(lm(y ~ x_vores)), col = "pink", lwd = 2)
lines(kvartal, fitted(lm(y ~ x_di)), col = "pink4", lwd = 2)
legend("topleft", legend = c("Faktisk vækst", "Vores bedste indikator", "DI-FTI"),
       col = c("grey70", "pink", "pink4"), lty = 1, lwd = c(2.5, 2, 2), cex = 0.8, bty = "n")
dev.off()

# Step 7: DI's periode og delperioder
#DI's periode: 2000K1-2016K2 er de første 66 kvartaler
p <- 1:66
c(R2_vores  = summary(lm(y[p] ~ x_vores[p]))$r.squared,
  R2_di     = summary(lm(y[p] ~ x_di[p]))$r.squared,
  cor_vores = cor(x_vores[p], y[p]),
  cor_di    = cor(x_di[p], y[p]))

#R² i to delperioder. Den anden periode er de sidste 40 kvartaler (2016K3-2026K2)
r2_periode <- function(r) round(c(vores = summary(lm(y[r] ~ x_vores[r]))$r.squared,
                                  di    = summary(lm(y[r] ~ x_di[r]))$r.squared), 2)
rbind(`2000K1-2016K2` = r2_periode(1:66),
      `2016K3-2026K2` = r2_periode(67:106))


#### --- Opgave 1.3: Spørgsmål i indikatoren --- ####
# Hvilke spørgsmål indgår i den indikator, som er bedst til at forklare variationen i forbruget? Giver
# kombinationen af spørgsmål analytisk mening? I bedes overveje alternative indikatorer fra jeres
# oversigt.


# Step 1: Mikro og makro
mikro <- c("F2", "F3", "F9", "F10", "F12", "F13")
makro <- c("F4", "F5", "F6", "F7", "F8")

#Vi tæller hvor mange mikro- og makrospørgsmål hver kombination har
spm_liste <- strsplit(df_r2$kombination, ".", fixed = TRUE)
df_r2$antal_mikro <- sapply(spm_liste, function(x) sum(x %in% mikro))
df_r2$antal_makro <- sapply(spm_liste, function(x) sum(x %in% makro))
df_r2$antal       <- sapply(spm_liste, length)

# Step 2: Gitter med antal mikro og makro
#Gitter: den højeste R² for hver kombination af antal mikro (rækker) og makro (kolonner)
gitter <- matrix(NA, nrow = 7, ncol = 6,
                 dimnames = list(paste0("mikro", 0:6), paste0("makro", 0:5)))
for (a in 0:6) {
  for (b in 0:5) {
    d <- df_r2[df_r2$antal_mikro == a & df_r2$antal_makro == b, ]
    if (nrow(d) > 0) gitter[a + 1, b + 1] <- max(d$r2)
  }
}
round(gitter, 3)

# Step 3: Grupper og bedste pr. gruppe
#Hver kombination får en gruppe ud fra sammensætningen
df_r2$gruppe <- ifelse(df_r2$antal_makro == 0, "ren mikro",
                       ifelse(df_r2$antal_mikro == 0, "ren makro",
                              ifelse(df_r2$antal_mikro > df_r2$antal_makro, "mikro-tung",
                                     ifelse(df_r2$antal_mikro < df_r2$antal_makro, "makro-tung", "ligelig"))))

#Den bedste kombination i hver gruppe, og hvor mange der var at vælge imellem
bedste_pr_gruppe <- do.call(rbind, lapply(split(df_r2, df_r2$gruppe), function(d) {
  r <- d[which.max(d$r2), c("kombination", "antal_mikro", "antal_makro", "r2", "RSS")]
  r$antal_kombi <- nrow(d)
  r
}))
bedste_pr_gruppe

# Step 4: RMSE
#RMSE: typisk fejl i procentpoint, regnet ud fra RSS
n <- length(y)
df_r2$RMSE <- sqrt(df_r2$RSS / n)
all.equal(1 - df_r2$RSS / sum((y - mean(y))^2), df_r2$r2)   #skal give TRUE

bedste_pr_gruppe$RMSE <- df_r2$RMSE[match(bedste_pr_gruppe$kombination, df_r2$kombination)]

#DI-FTI med som reference: 3 mikro (F2, F9, F10) og 1 makro (F4)
di_raekke <- df_r2[df_r2$kombination == "F2.F4.F9.F10", ]
df_rmse <- rbind(
  bedste_pr_gruppe[, c("kombination", "antal_mikro", "antal_makro", "r2", "RSS", "RMSE")],
  data.frame(kombination = "F2.F4.F9.F10", antal_mikro = 3, antal_makro = 1,
             r2 = di_raekke$r2, RSS = di_raekke$RSS, RMSE = di_raekke$RMSE,
             row.names = "DI-FTI")
)
df_rmse
sd(y)   #hvor meget væksten svinger i sig selv

# Step 5: Støjtest
#Støjtest: hvad sker der med adj. R², når ét spørgsmål fjernes?
X <- df_kvartal[ , col_names]   #de 106 kvartaler

round(cor(X, y), 2)   #korrelation mellem hvert spørgsmål og væksten

#For hvert spørgsmål i en kombination fjerner vi det og ser på adj. R²
#Negativ ændring = spørgsmålet bidrager. Tæt på nul eller positiv = ingen gevinst
stoejtest <- function(kombination) {
  spm <- strsplit(kombination, ".", fixed = TRUE)[[1]]
  if (length(spm) < 2) return(NA)
  adj_alle <- summary(lm(y ~ rowMeans(X[, spm, drop = FALSE])))$adj.r.squared
  sapply(spm, function(q) {
    rest <- setdiff(spm, q)
    summary(lm(y ~ rowMeans(X[, rest, drop = FALSE])))$adj.r.squared - adj_alle
  })
}

stoej_resultat <- lapply(c(bedste_pr_gruppe$kombination, "F2.F4.F9.F10"), stoejtest)
names(stoej_resultat) <- c(bedste_pr_gruppe$kombination, "F2.F4.F9.F10")
lapply(stoej_resultat, round, 4)

# Step 6: Multipel regression og korrelationer
#Multipel regression: hvert spørgsmål får sin egen vægt. Det er ikke det samme som gennemsnittet
multi_resultat <- lapply(c(bedste_pr_gruppe$kombination, "F2.F4.F9.F10"), function(k) {
  spm <- strsplit(k, ".", fixed = TRUE)[[1]]
  if (length(spm) < 2) return(NA)
  d <- data.frame(y = y, X[, spm, drop = FALSE])
  round(summary(lm(y ~ ., data = d))$coefficients, 3)
})
names(multi_resultat) <- c(bedste_pr_gruppe$kombination, "F2.F4.F9.F10")
multi_resultat

#Korrelationer mellem vinderens spørgsmål
round(cor(X[, c("F4", "F9", "F7", "F10", "F12", "F13")]), 2)

# Step 7: Bedste pr. antal, uden F7 og enkeltspørgsmål
#Bedste kombination for hvert antal spørgsmål (1 til 11)
bedste_pr_antal <- do.call(rbind, lapply(1:11, function(k) {
  d <- df_r2[df_r2$antal == k, ]
  d[which.max(d$r2), c("kombination", "antal", "r2", "RSS")]
}))
bedste_pr_antal

#De tre bedste uden F7
uden_F7 <- df_r2[!grepl("F7", df_r2$kombination), ]
head(uden_F7[order(-uden_F7$r2), c("kombination", "antal", "r2")], 3)

#Enkeltspørgsmålene
df_r2[df_r2$antal == 1, c("kombination", "r2")]

# Step 8: Figur 2: seks paneler
#Figur 2: seks paneler med gruppevinderne og DI-FTI
raekkefolge <- c("mikro-tung", "ligelig", "makro-tung", "ren mikro", "ren makro")
kombi  <- c(bedste_pr_gruppe[raekkefolge, "kombination"], "F2.F4.F9.F10")
titler <- c(raekkefolge, "DI-FTI")
farver <- c("hotpink3", "hotpink3", "hotpink3", "hotpink3", "hotpink3", "hotpink3")

png("Materiale/seks_paneler.png", width = 6.3, height = 8, units = "in", res = 300)
par(mfrow = c(3, 2), mar = c(3, 3.5, 3, 1), oma = c(2, 1.5, 4, 0))
par(cex = 1)   #skal stå efter mfrow, ellers bliver teksten for lille

for (i in 1:6) {
  x    <- samlet_indikator_forbrug[[kombi[i]]]
  fit  <- lm(y ~ x)
  r2_i <- format(round(summary(fit)$r.squared, 2), nsmall = 2, decimal.mark = ",")
  
  plot(kvartal, y, type = "l", lwd = 2.5, col = "grey70",
       ylim = range(y), xlab = "", ylab = "",
       main = paste0(titler[i], " (R² = ", r2_i, ")"), cex.main = 1, cex.axis = 0.9)
  abline(h = 0, lty = 3)
  lines(kvartal, fitted(fit), col = farver[i], lwd = 2)
}

mtext("Ren mikro og DI-FTI undervurderer faldet i 2009 mest,\nog ingen af indikatorerne rammer toppen i 2021",
      side = 3, outer = TRUE, line = 1, font = 2, cex = 1)
mtext("År", side = 1, outer = TRUE, line = 0.5, cex = 0.9)
mtext("Årlig realvækst, pct.", side = 2, outer = TRUE, line = 0, cex = 0.9)
dev.off()

# Step 9: Hvor rammer indikatorerne forkert?
#Hvor rammer indikatorerne forkert? Kvartalsnavne først, fx 2021.25 bliver til 2021K2
kv_navn <- paste0(floor(kvartal), "K", round((kvartal - floor(kvartal)) * 4) + 1)

res_vores <- resid(lm(y ~ x_vores))
res_di    <- resid(lm(y ~ x_di))
res_f10   <- resid(lm(y ~ samlet_indikator_forbrug[["F10"]]))

df_afvigelse <- data.frame(kvartal = kv_navn,
                           faktisk = round(y, 1),
                           gaet_vores = round(fitted(lm(y ~ x_vores)), 1),
                           res_vores = round(res_vores, 1),
                           gaet_di = round(fitted(lm(y ~ x_di)), 1),
                           res_di = round(res_di, 1))

#De 10 kvartaler hvor vores bedste og DI misser mest
head(df_afvigelse[order(-abs(df_afvigelse$res_vores)), ], 10)
head(df_afvigelse[order(-abs(df_afvigelse$res_di)), ], 10)

#Krisene: finanskrisen (række 36-38 er 2008K4-2009K2) og energikrisen (række 90-94 er 2022K2-2023K2)
r_krise <- c(36:38, 90:94)
data.frame(kvartal   = kv_navn[r_krise],
           faktisk   = round(y[r_krise], 1),
           res_f10   = round(res_f10[r_krise], 1),
           res_vores = round(res_vores[r_krise], 1),
           res_di    = round(res_di[r_krise], 1))

#Typisk fejl i krisevinduerne
rmse_vindue <- function(r) c(f10   = sqrt(mean(res_f10[r]^2)),
                             vores = sqrt(mean(res_vores[r]^2)),
                             di    = sqrt(mean(res_di[r]^2)))
round(rbind(finanskrise = rmse_vindue(35:40),
            energikrise = rmse_vindue(90:94)), 2)

# Step 10: Opsving efter nedgang
#Opsving efter en nedgang
foer_neg <- c(FALSE, y[-length(y)] < 0)   #TRUE hvis forrige kvartal var negativt
d_y      <- c(NA, diff(y))                #ændring i væksten fra forrige kvartal
opsving  <- foer_neg & !is.na(d_y) & d_y > 0
fortsat  <- foer_neg & !is.na(d_y) & d_y <= 0

data.frame(kvartal   = kv_navn[opsving],
           faktisk   = round(y[opsving], 1),
           res_vores = round(res_vores[opsving], 1),
           res_di    = round(res_di[opsving], 1),
           res_f10   = round(res_f10[opsving], 1))

#Gennemsnit og median i de tre grupper
gns <- function(g) c(n = sum(g), vores = mean(res_vores[g]), di = mean(res_di[g]), f10 = mean(res_f10[g]))
med <- function(g) c(vores = median(res_vores[g]), di = median(res_di[g]), f10 = median(res_f10[g]))
round(rbind(opsving = gns(opsving), fortsat_nedgang = gns(fortsat), oevrige = gns(!foer_neg)), 2)
round(rbind(opsving = med(opsving), fortsat_nedgang = med(fortsat), oevrige = med(!foer_neg)), 2)

#De kvartaler hvor nedgangen fortsætter
data.frame(kvartal   = kv_navn[fortsat],
           faktisk   = round(y[fortsat], 1),
           res_vores = round(res_vores[fortsat], 1),
           res_di    = round(res_di[fortsat], 1),
           res_f10   = round(res_f10[fortsat], 1))


#### --- Opgave 1.4: Forudsigelser med afsæt i indikatorerne --- ####
# Forudsig udviklingen i husholdningernes forbrugsudgift i 3. og 4. kvartal 2025. (Hint: brug jeres
# svar i opgave 2 fra OLA 2 sammen med jeres svar fra de forrige opgaver. Vær opmærksom på, om tallene
# fra forbrugerundersøgelsen for oktober er udgivet og I har den første måned i 4. kvartal)


# Step 1: Er oktober udgivet?
#Er oktober udgivet? Står der 2026-09-01, er den ikke
max(FTIALLEINDI$TID)

# Step 2: Modeller og 2026K3
#Modellerne trænes på de 106 kvartaler hvor væksten kendes
lm_vores <- lm(y ~ x_vores)
lm_di    <- lm(y ~ x_di)

#2026K3: indikatorværdien findes (række 107), men væksten er ikke udgivet endnu
x_k3_vores <- samlet_indikator_df_combi[107, "F4.F9.F7.F10.F12.F13"]
x_k3_di    <- samlet_indikator_df_combi[107, "F2.F4.F9.F10"]

predict(lm_vores, newdata = data.frame(x_vores = x_k3_vores), interval = "prediction")
predict(lm_di,    newdata = data.frame(x_di    = x_k3_di),    interval = "prediction")

# Step 3: Kan første måned stå for hele kvartalet?
#Månedlige værdier: gennemsnit af spørgsmålene i hver måned
maanedlig <- function(koder) {
  d <- FTIALLEINDI[sub(" .*", "", FTIALLEINDI$INDIKATOR) %in% koder, ]
  tapply(d$value, d$TID, mean)
}
m_vores <- maanedlig(c("F4", "F9", "F7", "F10", "F12", "F13"))
m_di    <- maanedlig(c("F2", "F4", "F9", "F10"))
tail(round(m_vores, 1), 3)

#Kan første måned stå for hele kvartalet? Vi tester på de tidligere kvartaler
lav_kvartaler <- function(m) {
  m <- m[names(m) >= "2000-01-01"]
  m <- m[1:(3 * floor(length(m) / 3))]
  matrix(m, nrow = 3)
}
mat_v <- lav_kvartaler(m_vores)
mat_d <- lav_kvartaler(m_di)

kv_v <- colMeans(mat_v)
kv_d <- colMeans(mat_d)

dim(mat_v)   #107 kvartaler
all.equal(unname(kv_v[length(kv_v)]), x_k3_vores)   #skal give TRUE

c(cor_vores = cor(mat_v[1, ], kv_v), cor_di = cor(mat_d[1, ], kv_d))
c(sd_afv_vores = sd(mat_v[1, ] - kv_v), sd_afv_di = sd(mat_d[1, ] - kv_d))

# Step 4: Bud på 2026K4
#K4 (oktober til december) mangler. Vi laver to bud ud fra de seneste måneder
n_m      <- length(m_vores)
x0_vores <- as.numeric(m_vores[n_m])
x0_di    <- as.numeric(m_di[n_m])

bud <- data.frame(
  bud_K4  = c("Seneste måned alene", "Seneste tre måneder (gennemsnit)"),
  x_vores = c(x0_vores, mean(as.numeric(m_vores[(n_m - 2):n_m]))),
  x_di    = c(x0_di,    mean(as.numeric(m_di[(n_m - 2):n_m])))
)
bud$prognose_vores <- round(predict(lm_vores, newdata = data.frame(x_vores = bud$x_vores)), 2)
bud$prognose_di    <- round(predict(lm_di,    newdata = data.frame(x_di    = bud$x_di)), 2)
bud

predict(lm_vores, newdata = data.frame(x_vores = x0_vores), interval = "prediction")
predict(lm_di,    newdata = data.frame(x_di    = x0_di),    interval = "prediction")

# Step 5: Følsomhed
#Følsomhed: hvad sker der hvis tilliden flytter sig ét typisk kvartalsskift?
sd_vores <- sd(diff(samlet_indikator_df_combi[["F4.F9.F7.F10.F12.F13"]]))
sd_di    <- sd(diff(samlet_indikator_df_combi[["F2.F4.F9.F10"]]))

scenarie <- function(model, navn, x0, s) {
  nydata <- setNames(data.frame(c(x0 - s, x0, x0 + s)), navn)
  round(predict(model, newdata = nydata), 2)
}

data.frame(
  scenarie_K4 = c("Lavere tillid (-1 sd)", "Uændret (seneste måned)", "Højere tillid (+1 sd)"),
  vores = scenarie(lm_vores, "x_vores", x0_vores, sd_vores),
  di    = scenarie(lm_di,    "x_di",    x0_di,    sd_di)
)


#### --- Opgave 1.5: Mikroøkonomisk indikator --- ####
# Find den bedste indikator, der alene består af mikroøkonomiske spørgsmål i
# forbrugertillidsundersøgelsen og sammenlign indikatoren med jeres tidligere svar i opgave 1.


# Step 1: De mikroøkonomiske kombinationer
#Kun kombinationer hvor alle spørgsmål er mikro. Med 6 mikrospørgsmål er der 2^6 - 1 = 63
er_mikro <- sapply(spm_liste, function(x) all(x %in% mikro))
sum(er_mikro)   #skal give 63

df_mikro     <- df_r2[er_mikro, ]
bedste_mikro <- df_mikro[which.max(df_mikro$r2), ]
bedste_mikro

# Step 2: Bedste mikroindikator pr. antal
#Bedste mikroindikator for hvert antal spørgsmål
bedste_mikro_pr_antal <- do.call(rbind, lapply(1:6, function(k) {
  d <- df_mikro[df_mikro$antal == k, ]
  d[which.max(d$r2), c("kombination", "antal", "r2", "RSS")]
}))
bedste_mikro_pr_antal

# Step 3: Sammenligning med de tidligere svar
#Vores bedste, DI-FTI og bedste mikro i samme tabel
x_mikro <- samlet_indikator_forbrug[[bedste_mikro$kombination]]

df_15 <- data.frame(
  indikator   = c("Vores bedste", "DI-FTI", "Bedste mikro"),
  kombination = c(bedste$kombination, di$kombination, bedste_mikro$kombination),
  r2          = c(bedste$r2, di$r2, bedste_mikro$r2),
  RSS         = c(bedste$RSS, di$RSS, bedste_mikro$RSS),
  korrelation = c(cor(x_vores, y), cor(x_di, y), cor(x_mikro, y))
)
df_15
df_15$korrelation^2   #skal ligge tæt på r2

