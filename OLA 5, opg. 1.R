# =============================================================================
# OLA 5: Opgave 1 – IoT og Retail
# =============================================================================
# Aktivere pakker
library(jsonlite) # fromJSON: JSON til dataframe
library(tidyverse) # dplyr og ggplot2
library(lubridate) # Tid og datoer
library(plumber) # API-pakken (selve API'et kører på serveren)

#### --- Opgave 1.1: Opstil en model for måling af aktivitet --- ####
# Step 1: Server og nøgle
# Serveren skal være tændt. Nøglen ligger i .Renviron, ikke på GitHub
server <- "http://13.62.102.246:8000"
noegle <- Sys.getenv("SENSOR_API_KEY")


# Step 2: Hente data fra databasen via API'et (GET)
# Testen var dagen før vi lavede grafen, så vi henter de seneste 48 timer
# OBS: Nu er testen ældre end 48 timer, så skriv fx timer=500 i stedet for timer=48
url_passager  <- paste0(server, "/passages?timer=48&key=", noegle)
url_maalinger <- paste0(server, "/measurements?timer=48&key=", noegle)

# fromJSON laver JSON'en om til en dataframe
df_passager_raa  <- fromJSON(url_passager)  %>% as_tibble()
df_maalinger_raa <- fromJSON(url_maalinger) %>% as_tibble()


# Step 3: Gøre tiden læsbar og give retningen et navn
# measured_at er millisekunder siden 1970, /1000 giver sekunder
# direction: 1 = ind, -1 = ud, resten = ukendt
df_passager <- df_passager_raa %>%
  mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen"),
         retning = case_when(direction ==  1 ~ "ind",
                             direction == -1 ~ "ud",
                             TRUE            ~ "ukendt"))

df_maalinger <- df_maalinger_raa %>%
  mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen"))


# Step 4: Kun testen kl. 15:30-16:15 d. 2. december
start <- ymd_hm("2026-12-02 15:30", tz = "Europe/Copenhagen")
slut  <- ymd_hm("2026-12-02 16:15", tz = "Europe/Copenhagen")

# Kun målinger med ekko (afstand), altså noget i strålen
df_maal <- df_maalinger %>%
  filter(tid >= start, tid <= slut, !is.na(distance_cm))

# Alle passager i testen
df_test <- df_passager %>%
  filter(tid >= start, tid <= slut, location != "test")

# Kun passager der er personer
df_pers <- df_test %>%
  filter(person == 1)


# Step 5: Tjekke tallene til teksten
nrow(df_test) # skal give 59 passager
nrow(df_pers) # skal give 26 personer
df_pers %>% count(retning) # 11 ind, 9 ud, 6 ukendt
nrow(df_maal) # skal give 262 målinger med afstand


# Step 6: Graf over testen
# Sorte punkter = målinger. Streger = personer, farvet efter retning
ggplot() +
  geom_point(data = df_maal, aes(x = tid, y = distance_cm),
             color = "black", size = 2) +
  geom_vline(data = df_pers, aes(xintercept = tid, color = retning),
             alpha = 1) +
  scale_color_manual(values = c(ind = "green", ud = "red", ukendt = "pink")) +
  labs(title = "Sensoren fangede 26 af 37 personer i indgangen på EK Lyngby",
       subtitle = "Sorte punkter er målinger. Stregerne er personer, farvet efter retning",
       x = "Tid d. 2. december", y = "Afstand (cm)", color = "Retning",
       caption = "Kilde: egne målinger med HC-SR04, gemt i MySQL på AWS") +
  theme_classic()

# Gemme grafen
ggsave("OLA5/graf_1_1.png", width = 10, height = 5, dpi = 300)