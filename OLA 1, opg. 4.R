# =============================================================================
# OLA 1: Opgave 4 - Dataframes 
# =============================================================================
# Aktivere pakker
library(tidyr)

#### --- Opgave 4.1: Månedlige observationer --- ####

# Lave data til kolonner
#Kolonne 1: Klasser
Klasser <- rep(LETTERS[1:4], each = 9)

Uger <- rep(seq(1, 9), times = 4)

Score <- sample(c(00,02,4,7,10,12), size=36, replace = TRUE)

#Lave en data frame kolonner og værdier
df <- data.frame("Klasse" = Klasser, 
                 "Uge" = Uger, 
                 "Score" = Score)



#### --- Opgave 4.2: Kvartalsvise observationer --- ####

# Oprette ny tom dataframe, til nye værdier
kvt_df <- data.frame(Klasser = character(), Uge = numeric(), Score = numeric())

# Lave for Loop til data frame
for (i in 1:nrow(df)) {
  if (i %% 3 == 0) {
    gns <- round(mean(df$Score[(i-2):i]))
    ny_raekke <- data.frame(Klasse = df$Klasse[i], 
                            Uge = df$Uge[i],
                            Score = gns)
    kvt_df <- rbind(kvt_df, ny_raekke)
  }
}



#### --- Opgave 4.3: Pivot  --- ####

# Lave en ny dataframe
kvt_wide <- pivot_wider(kvt_df, 
                        names_from = Klasse, 
                        values_from = Score)

