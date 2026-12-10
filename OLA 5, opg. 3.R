# =============================================================================
# OLA 5: Opgave 3 – Spørgeskema og Cumulative Link Models
# =============================================================================
# Aktiverer alle pakker
library(readr) # Indlæser CSV-filer
library(ordinal) # clm() - Cumulative Link Models
library(dplyr) # filter(), mutate(), select() m.m.
library(ggplot2) # Grafer - visualisering
library(scales) # Formatér akser og labels

#### --- Opgave 3.0: Indlæse og rense data --- ####
# Step 1: Indlæse data
data <- read_csv2("Materiale/regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv")

# Undersøge data - hurtigt
# Hvor mange rækker og kolonner?
dim(data)

# Første kolonne er spørgsmålet - giv den et kort navn
names(data)[1] <- "svar"

# Step 2: Vælge de kolonner vi skal bruge

# Vi bruger 2020-tal, fordi næsten alle 2021-tal mangler.
# select() vælger kolonner og giver dem samtidig korte navne.
df <- data %>%
  select(svar,
         balance   = `Balance 2020 (1.000 kr)`,
         afkast20    = `Afkastningsgrad 2020 (%)`,
         afkast19    = `Afkastningsgrad 2019 (%)`, # Bruges i egne variable
         afkast16    = `Afkastningsgrad 2016 (%)`, # Bruges i egne variable
         soliditet = `Soliditetsgrad 2020 (%)`,
         ansatte   = `Antal ansatte Cvr-nr.`,
         likviditet  = `Likviditetsgrad 2020 (%)`,
         egenkapital = `Egenkapital 2020 (1.000 kr)`,
         ek_forrent  = `Egenkapital forrentning 2020 (%)`,
         etab_dato   = Etableringsdato,
         branchekode = `Branchekode primær`,
         kortfristet_gæld = `Kortfristet gæld 2020 (1.000 kr)`, # Bruges til egne variabler
         langfristet_gæld = `Langfristet gæld 2020 (1.000 kr)`) # Bruges til egne variabler

# Step 3: Rense rå data til videre brug generelt

# Overskrive dårlig, med dårlige
df[df$svar == "Dårlig", "svar"] <- "Dårlige"
unique(df$svar)

#### --- Opgave 3.1: Illustration af spørgsmålet --- ####
# Step 1: Bruge dplyr til at lave plot-df
spg_gruppering <- df |>
  group_by(svar) |>
  summarise(df = n())

names(spg_gruppering)[2] <- "antal"

# Step 2: Lave det om til procent
spg_gruppering$procent <- round((spg_gruppering$antal / sum(spg_gruppering$antal)) * 100)

# Step 3: Sætte det op i et plot
ggplot(spg_gruppering, aes(x = svar, y = procent, fill = svar)) +
  geom_col() +
  geom_text(aes(label = paste0(procent, "%")), vjust = -0.5, size = 5) +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        plot.subtitle = element_text(size = 15),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(angle = 0, vjust = 1, size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode", "Gode", "Neutrale", "Dårlige", "Meget dårlige", "Ved ikke")) +
  scale_fill_manual(values = c("Meget gode" = "pink",
                               "Gode" = "palevioletred3",
                               "Neutrale" = "pink",
                               "Dårlige" = "pink",
                               "Meget dårlige" = "pink",
                               "Ved ikke" = "lightgrey")) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Danske virksomheder ser overvejende positivt på lånemulighederne",
       x = "Anser lånemulighederne for",
       y = "Pct.",
       caption = "Kilde: Fiktiv data & Egne beregninger")



#### --- Opgave 3.2: Cumulative Link Models --- ####
# Step 1: Gøre data klar til modellen
# Hvilke variable? Alder(beregning, vi gør ikke mere ved den), Størrelse(klasser), 
# Soliditetsgraden(seneste), likviditetsgraden(seneste), log(balance)
colnames(df)
data_sub_clm <- df

data_sub_clm[is.na(data_sub_clm$langfristet_gæld), "langfristet_gæld"] <- 0 # Antage at NA = ingen langfristet gæld

data_sub_clm <- na.omit(data_sub_clm) # Fjerner 75 rækker :))

# Fjerne "Ved ikke" svar
data_sub_clm <- data_sub_clm[!(data_sub_clm$svar == "Ved ikke"), ] # Fjerner 46 rækker

unique(data_sub_clm$svar)
table(data_sub_clm$svar)

# Step 2: Lave nye variable - alder og gearing
# Lave alder
alderBr <- function(opført) {
  retval = 0
  if (opført > 0) {
    retval = 2026 - opført
  } else {
    retval = "NA"
  }
  return(retval)
}

# Lave kolonner med etableringsår, samt alder
data_sub_clm$år <- as.numeric(gsub("^.{6}", "", data_sub_clm$etab_dato))
data_sub_clm$alder <- sapply(data_sub_clm$år, alderBr)

# Lave gearing
data_sub_clm$gældsforpligtigelser <- data_sub_clm$kortfristet_gæld +
  data_sub_clm$langfristet_gæld

data_sub_clm$gearing <- round(data_sub_clm$gældsforpligtigelser / 
                                data_sub_clm$egenkapital, 4) * 100


# Step 3: "Svar" som factor (ordnet fra dårligst til bedst)
data_sub_clm$svar <- factor(data_sub_clm$svar,
                            levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode"),
                            ordered = TRUE)

# Step 4: Beskrivende statistik - gns. af hver variabel for de tre svargrupper
# (Fra gruppens fil Opg3_beskrivende_statistik.R)
var_plot_data <- data_sub_clm
# Lave til char så de kan overskrives
var_plot_data$svar <- as.character(var_plot_data$svar)

# Samle i positiv, neutral og negativ
var_plot_data[var_plot_data$svar == "Meget dårlige" | 
                var_plot_data$svar == "Dårlige", 1] <- "Meget dårlige/dårlige"
var_plot_data[var_plot_data$svar == "Meget gode" | 
                var_plot_data$svar == "Gode", 1] <- "Meget gode/gode"

# Tilbage som factor
var_plot_data$svar <- factor(var_plot_data$svar,
                             levels = c("Meget dårlige/dårlige", "Neutrale", "Meget gode/gode"),
                             ordered = TRUE)

# Gns. balance for hver svargruppe
ggplot(var_plot_data, aes(x = svar, y = balance, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  stat_summary(fun = mean, geom = "text",
               aes(label = paste0(format(round(after_stat(y)), big.mark = ".", decimal.mark = ",", trim = TRUE), " t.kr.")),
               vjust = -0.5, size = 4.5) +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ","),
                     expand = expansion(mult = c(0, 0.1))) +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(y = "Gns. balancesum (1.000 kr.)",
       x = "Anser lånemuligheder som",
       title = "Virksomheder med høj gns. balancesum, ser mere positivt på lånemuligheder",
       caption = "Kilde: Fiktiv data & Egne beregninger")



# Gns. soliditetsgrad for hver svargruppe
ggplot(var_plot_data, aes(x = svar, soliditet, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  scale_y_continuous(labels = label_number(suffix = " %")) +
  labs(x = "Anser lånemuligheder som",
       y = "Soliditetsgrad",
       title = "Virksomheder med en højere soliditetsgrad, ser mere positivt på lånemulighederne",
       caption = "Kilde: Fiktiv data & Egne beregninger")



# Gns. afkastningsgrad for hver svargruppe
ggplot(var_plot_data, aes(x = svar, afkast20, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_y_continuous(labels = label_number(suffix = " %")) +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(y = "Afkastningsgrad",
       x = "Anser lånemulighederne som",
       title = "Det er intet overordnet mønster mellem afkastningsgraden og virksomheders syn på lånemulighederne")



# Gns. likviditetsgrad for hver svargruppe
ggplot(var_plot_data, aes(x = svar, likviditet, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_y_continuous(labels = label_number(suffix = " %")) +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(x = "Anser lånemuligheder som",
       y = "Likviditetsgrad",
       title = "Det er intet overordnet mønster mellem likviditet og virksomheders syn på lånemulighederne",
       caption = "Kilde: Fiktiv data & Egne beregninger")



# Gns. alder for hver svargruppe
ggplot(var_plot_data, aes(x = svar, alder, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_y_continuous(labels = label_number(suffix = " år")) + # ÆNDRET: fjernet en ekstra linje med " %", som overskrev " år"
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(x = "Anser lånemuligheder som",
       y = "Virksomhedens alder",
       title = "Ældre virksomheder ser mere positivt på lånemulighederne",
       caption = "Kilde: Fiktiv data & Egne beregninger")



# Gns. gearing for hver svargruppe
ggplot(var_plot_data, aes(x = svar, gearing, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_y_continuous(labels = label_number(suffix = " %")) +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(x = "Anser lånemuligheder som",
       y = "Gearing",
       title = "Generelt kigger virksomheder med lavere gearing mere positivt på deres lånemuligheder",
       caption = "Kilde: Fiktiv data & Egne beregninger")



# Gns. antal ansatte for hver svargruppe
ggplot(var_plot_data, aes(x = svar, ansatte, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(x = "Anser lånemuligheder som",
       y = "Antal ansatte",
       title = "Generelt kigger virksomheder med flere ansatte, mere positivt på deres lånemuligheder",
       caption = "Kilde: Fiktiv data & Egne beregninger")

# Step 5: Cumulative Link Modeller
# Høj korrelation, måske en rygdækning til fravalg g. multikul
cor(data_sub_clm$balance, data_sub_clm$ansatte) 

# CLM - flere modeller
clm_test <- clm(svar ~ log(balance) + log(likviditet) + log(gearing) + afkast20 +
                  soliditet + log(ansatte) + alder + log(gearing), data = data_sub_clm) # Alle var. fra beskrivende statestik
summary(clm_test)

# Test med at pille forskellige variable ud, multikulunaritet
clm_u_balance <- clm(svar ~ log(likviditet) + log(gearing) + afkast20 +
                       soliditet + log(ansatte) + alder + log(gearing), data = data_sub_clm)
summary(clm_u_balance)

clm_u_balance_ansatte <- clm(svar ~ log(likviditet) + log(gearing) + afkast20 +
                               soliditet + alder + log(gearing), data = data_sub_clm)
summary(clm_u_balance_ansatte)

clm_u_balance_ansatte_alder <- clm(svar ~ log(likviditet) + log(gearing) + afkast20 +
                                     soliditet + log(gearing), data = data_sub_clm)
summary(clm_u_balance_ansatte_alder)

# TILFØJET: Modellerne fra rapporten, som manglede i koden ----
# Test uden gearing (rapporten: soliditet bliver positiv, AIC 9.556)
clm_u_gearing <- clm(svar ~ log(balance) + log(likviditet) + afkast20 +
                       soliditet + log(ansatte) + alder, data = data_sub_clm)
summary(clm_u_gearing)

# Uden balance og gearing (rapporten: log(ansatte) skifter fortegn, AIC 10.223)
clm_u_balance_gearing <- clm(svar ~ log(likviditet) + afkast20 +
                               soliditet + log(ansatte) + alder, data = data_sub_clm)
summary(clm_u_balance_gearing)

# log(balance) sammen med én anden variabel ad gangen
summary(clm(svar ~ log(balance) + log(likviditet), data = data_sub_clm))
summary(clm(svar ~ log(balance) + afkast20, data = data_sub_clm))
summary(clm(svar ~ log(balance) + soliditet, data = data_sub_clm))
summary(clm(svar ~ log(balance) + log(ansatte), data = data_sub_clm)) # Eneste signifikante (negativ)
summary(clm(svar ~ log(balance) + alder, data = data_sub_clm))
# Slut på det tilføjede ----

# Step 6: Endelig CLM model
endelig_clm <- clm(svar ~ log(balance), data = data_sub_clm) # Endelig model
summary(endelig_clm)

# Step 7: Odds ratio
#vi henter vores koefficient for log(balance) (estimatet)

beta <- coef(endelig_clm)["log(balance)"]

#nu kigger vi på hvor mange gange oddsene bliver større når balancen fordobles

2^beta

#hvad med hvis balancen tidobles?

10^beta

# Step 8: Sandsynligheder i hånden for en balance på 5 mio. kr.
# nu henter vi tærsklerne fra modellen

taerskler <- coef(endelig_clm)[1:4]

#hvor vil de forkellige balancesumme så ligge indenfor tærsklerne?
#vi kigger på en balancesum på 5. mio. kr.
#vi bruger 5000, da data er i 1000. kr.

placering <- beta * log(5000)
placering

#hvis vi kigger på tærsklerne kan vi se at en virksomhed med balancesum på 5. mio. kr.
#vil ligge i feltet "Gode"

#kumulative sandsynligheder: for hver tærskel regner vi ud,
# hvor stor chancen er for at ligge under den

kum <- plogis(taerskler-placering)
kum

#Ved stregen Neutrale|Gode er afstanden 8,19 − 8,31 = −0,12. Det er tæt på 0
#og derfor er chancen tæt på 50 % (47 %). Virksomheden står næsten lige oven på stregen.
#8.19 er vores tærskel for neutrale|gode og 8.31 er virksomhedens placering

meget_daarlige <- kum[1]
daarlige <- kum[2]-kum[1]
neutrale <- kum[3]-kum[2]
gode <- kum[4]-kum[3]
meget_gode <- 1-kum[4]

# Sandsynligheder går fra 0 til 1, så de fem svar skal tilsammen give 1
meget_daarlige + daarlige + neutrale + gode + meget_gode

#vi gemmer nu de forskellige sansyndligheder

sandsynlighed <- c(meget_daarlige, daarlige, neutrale, gode, meget_gode)
names(sandsynlighed) <- c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode")

round(sandsynlighed*100,1)

# Step 9: Samme udregning med predict for flere størrelser
#Dette er hvad predict gør, men i stedet for at gøre det manuelt, så bruger vi predict


nye_virksomheder <- data.frame(balance = c(1000,5000,10000,25000,100000))

predict(endelig_clm, newdata = nye_virksomheder, type = "prob")

#Vi kan se at vi får de samme tal i række 2 (5. mio. kr.) som vores egen udregning

# predict() giver en liste. Vi henter "fit" ud, som er sandsynlighederne, og gemmer dem

sands <- predict(endelig_clm, newdata = nye_virksomheder, type = "prob")$fit
# Lav om til procent
sands <- round(sands * 100, 1)
# Læg positive og negative svar sammen, det er nemmere at formidle med få tal
#derfor udelader vi neutrale her
positivt <- sands[, "Gode"] + sands[, "Meget gode"]
negativt <- sands[, "Dårlige"] + sands[, "Meget dårlige"]


#nu samler vi det hele i en tabel med balancen i mio. kr.

data.frame(balance_mio = nye_virksomheder$balance / 1000, positivt, negativt)

#### --- Opgave 3.3: Illustration af forklarende variable --- ####
# Step 1: Lave en log kolonne
plot_data_balance <- data_sub_clm
plot_data_balance$logBalance <- log(plot_data_balance$balance)

plot_data_balance$svar <- as.character(plot_data_balance$svar) # Ellers kan den ikke overwrite det

# Step 2: Samle negative og positive retninger
plot_data_balance[plot_data_balance$svar == "Meget dårlige" | 
                    plot_data_balance$svar == "Dårlige", 1] <- "Meget dårlige/dårlige"
plot_data_balance[plot_data_balance$svar == "Meget gode" | 
                    plot_data_balance$svar == "Gode", 1] <- "Meget gode/gode"

# Step 3: Plotte det
ggplot(plot_data_balance, aes(x = svar, y = logBalance, fill = svar)) +
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(title = "Virksomheder med højere balance, kigger mere positivt på lånemulighederne",
       caption = "Kilde: Fiktiv data & Egne beregninger",
       y = "log(Balance)",
       x = "Anser lånemulighederne for")