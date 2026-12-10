# =============================================================================
# OLA 2: Opgave 1: Boliger og DST
# =============================================================================
# Aktivere pakker
library(dkstat) # Danmarks Statistik API pakke
library(tidyr) # Ryde op og strukturerer
library(ggplot2) # Grafter og plots

#### --- Opgave 1.1: Det første skridt --- ####
# Undersøge og indhente alle datasæt
dst_get_tables()
# Undersøge valgte datasæts værdier
dst_meta("BY3")

# Hente variable for datasæt by3
by3_meta <- dst_meta(table = "BY3", lang = "da")
by3_meta$variables

#Indlæs datasæt
by3_data <- dst_get_data(
  table = "BY3",
  BYER = "*",
  Tid  = "2026",
  FOLKARTAET = "Folketal",
  meta_data = by3_meta,
  lang = "da"
)


#Sum data - validering med det danske befolkningstal
sum(by3_data$value) # 6.025.603

# Rensning af data
# Trin 1: Fjern 0-værdier FØRST
byer3_ren <- by3_data[by3_data$value != 0, ]

# Trin 2: Fjern "Uden fast bopæl" fra den RENSEDE data
byer3_ren <- byer3_ren[!grepl("Uden fast bopæl", byer3_ren$BYER), ]

# Trin 3: Fjern "Landdistriker" fra den Rensede data
byer3_ren <- byer3_ren[!grepl("Landdistrikter", byer3_ren$BYER), ]

# Tjek resultatet
nrow(byer3_ren)
sum(byer3_ren$value) # 5.342.281



#### --- Opgave 1.2: Kategori-variabel. --- ####
# Funktion til at rense by navne
rens_by <- function(x) {
  x <- tolower(x)                      # alt til små bogstaver
  x <- gsub("\\s*\\(.*?\\)", "", x)    # fjern alt i parentes
  x <- gsub("[0-9]", "", x)            # fjern tal/id'er
  x <- gsub("æ", "ae", x)
  x <- gsub("ø", "oe", x)
  x <- gsub("å", "aa", x)
  x <- gsub("é", "e", x)
  x <- gsub("-", " ", x)               # bindestreg til mellemrum
  trimws(x)                            # fjern mellemrum i enderne
}

# Lave kolonne i datasættet der har renset bynavn
byer3_ren$by <- rens_by(byer3_ren$BYER)

# Samle byer til en række pr. by
by3_samlet <- aggregate(value ~ by, data = byer3_ren, FUN = sum)
sum(duplicated(byer3_ren$by)) # test er om der er flere af samme navn, skal være 0

# Lave by kategorier
by3_samlet$bykategori <- ifelse(
  by3_samlet$value < 1000, "landsby",
  ifelse(
    by3_samlet$value < 5000, "lille by",
    ifelse(
      by3_samlet$value < 20000, "almindelig by",
      ifelse(
        by3_samlet$value < 100000, "større by", 
        "storby"
      )
    )
  )
) # Evt. specificerer kategorigrænserne

# Tjekke at alle kategorier har byer
table(by3_samlet$bykategori)



#### --- Opgave 1.3 --- ####
# Indlæse renset boligsien data fra OLA 1.
source("Materiale/OLA 1, opg. 2.R")

# Merge de to datasæt i et nyt samlet datasæt
samlet_df <- merge(
  boligsiden_u_ol[ , c("by", "pris", "kvmpris", "region")],
  by3_samlet[ , c("by", "bykategori", "value")],
  by = "by",
  all.x = TRUE
)

# Teste om har "tilføjet" boliger i mergen
nrow(boligsiden_u_ol) == nrow(samlet_df) # skal være TRUE

# Fjerne NA værdier
samlet_df <- na.omit(samlet_df)


### --- Opgave 1.4 --- ###
# Plotte den gennemsnitlige kvm pris, for bykategorierne
ggplot(samlet_df, aes(x = reorder(bykategori, -kvmpris), y = kvmpris)) +
  stat_summary(fun = mean, geom = "col", fill = "pink3") +
  stat_summary(fun = mean, geom = "text",
               aes(label = paste0(format(round(after_stat(y)), big.mark = ".",
                                         decimal.mark = ","), " kr.")), vjust = -0.5) +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold"),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = 1),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic")) +
  labs(x = "Bykategori",
       y = "Kvadratmeterpris",
       title = "Kvadratmeterprisen er højest i storbyer",
       subtitle = "Kvm. prisen falder gradvist, jo mindre bykategorien bliver",
       caption = "Kilde: Boligsiden data, Danmarks Statistik & Egne beregninger") +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr."))
  






