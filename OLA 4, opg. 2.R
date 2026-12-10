# =============================================================================
# OLA 4: Opgave 2 – SQL
# =============================================================================

#### --- Opgave 2.1: Oprette skemaet for bilbasen --- ####
# For at kunne gemme bilerne i databasen er det vigtigt at oprette et skema, hvor man har invariante
# entiteter organiseret i tabeller med fremmed-nøgler så de kan linkes sammen, samt variende data i
# tidsserieagtige tabeller, hvor man linker til den sidst-forekommende observation. Jeres design skal
# beskrives i et ER-diagram og jeres DDL-statements skal ligge på github med filextension .sql.
# 
# Opgave 2.1 er lavet i SQL (DBeaver) og ligger i filen "OLA 4, opg. 2.1.sql"



#### --- Opgave 2.2: Gemme bilerne i database --- ####
# I skal nu gemme jeres første scrape-resultat i jeres database. I kan lade R-driveren gøre arbejdet med
# at oprette skemaet men I skal sørge for at der er plads til det, som R-driveren sætter på datatyperne.
# I skal desuden definere carid som primær nøgle. Jeres INSERT-statements skal også ligge på github.

library(DBI)
library(RMariaDB)
library(dplyr)
library(stringr)
# Step 1: Lad os få data ind i databasen

# starter med forbindelse til databasen.
con <- dbConnect(MariaDB(),
                 db = "bilbasen",
                 host = "localhost",
                 user = "root",
                 password = Sys.getenv("MYSQL_PWD"),
                 port = 3306)



# tjek at vi er inde i den rigtige database
dbGetQuery(con, "SELECT DATABASE()")
dbListTables(con)

# Step 2: Gør data klar til de tre tabeller

#kør Opg_1.1.R først, så df_mercedes_OLA ligger i environment

#forhandler: én række pr. kombination af logo og sted, og hver får et nummer
#kolonnenavnene skal hedde præcis det samme som i databasen
df_forhandler <- df_mercedes_OLA %>%
  distinct(forhandler_logo, sted) %>%
  mutate(forhandler_id = row_number()) %>%
  rename(logo = forhandler_logo)

#biler: forhandlerens nummer hentes via logo og sted
#carid skal være tal, for den er INT i databasen. str_extract gav os tekst
#\\D betyder alt der ikke er et ciffer, så "126.000 km" bliver til 126000
df_biler <- df_mercedes_OLA %>%
  left_join(df_forhandler, join_by(forhandler_logo == logo, sted)) %>%
  mutate(carid = as.integer(carid),
         år = as.integer(str_extract(årgang, "\\d{4}$")),
         km = as.integer(str_remove_all(km, "\\D")),
         sold = FALSE) %>%
  select(carid, forhandler_id, link, model, variant, år, km, beskrivelse, email, telefon, sold)

#pris: prisid laver databasen selv, så den skal ikke med
df_pris <- df_mercedes_OLA %>%
  mutate(carid = as.integer(carid),
         pris = as.integer(pris_kr)) %>%
  select(carid, pris, scrapedate)


# Step 3: Tjek før vi sender noget

#skal give ca. 455, 2836 og 2836
nrow(df_forhandler)
nrow(df_biler)
nrow(df_pris)

#carid må ikke være NA og ikke gå igen, for det er primærnøglen. Begge skal give 0
sum(is.na(df_biler$carid))
sum(duplicated(df_biler$carid))

#passer teksten ind i kolonnerne? link, variant og email max 255, sted max 100
max(str_length(df_biler$link), na.rm = TRUE)
max(str_length(df_biler$variant), na.rm = TRUE)
max(str_length(df_biler$email), na.rm = TRUE)
max(str_length(df_forhandler$sted), na.rm = TRUE)

# Step 4: Send data til databasen
#append = TRUE betyder, at R putter rækker i de tabeller, vi lavede i 2.1, i stedet for at lave nye
#rækkefølgen er vigtig: forhandler før biler, biler før pris, ellers brokker fremmednøglerne sig
dbWriteTable(con, "forhandler", df_forhandler, append = TRUE, row.names = FALSE)
dbWriteTable(con, "biler", df_biler, append = TRUE, row.names = FALSE)
dbWriteTable(con, "pris", df_pris, append = TRUE, row.names = FALSE)

#tjek: skal give 455, 2836 og 2836
dbGetQuery(con, "SELECT COUNT(*) FROM forhandler")
dbGetQuery(con, "SELECT COUNT(*) FROM biler")
dbGetQuery(con, "SELECT COUNT(*) FROM pris")

#og viewet fra 2.1 skal nu vise den nyeste pris for hver bil
dbGetQuery(con, "SELECT * FROM seneste_pris LIMIT 5")

# Step 5: INSERT-statements til GitHub

#sqlAppendTable laver de INSERT-sætninger, som dbWriteTable sendte til databasen
#datoen laves om til tekst først, ellers kommer den uden '' og MySQL læser 2026-11-17 som et regnestykke
inserts <- c(sqlAppendTable(con, "forhandler", df_forhandler, row.names = FALSE),
             sqlAppendTable(con, "biler", df_biler, row.names = FALSE),
             sqlAppendTable(con, "pris", df_pris %>% mutate(scrapedate = as.character(scrapedate)), row.names = FALSE))

#gemmer dem som .sql, i samme rækkefølge som de blev sendt
writeLines(c("USE bilbasen;", paste0(inserts, ";")),
           "~/Dataanalyse/StudygroupYAYAYA/OLA4/Endelige afleveringsfiler/Opgaver/Opg_2.2_inserts.sql")



#### --- Opgave 2.3: Opdatere databasen ud fra den simulerede kørsel --- ####
# I skal konstruere en ny testkørsel – kørsel-II - ud fra en kørsel I lavede i opgave 1.1. Kørslen skal
# have en scrapedate som ligger én dag senere. Kørsel-II skal have 2 rækker med nye biler, 3 rækker med
# ændrede priser og så skal der mangle 5 rækker fra den oprindelige testkørsel så I kan simulere at
# bilerne er blevet solgt. Find a) Nye records, b) Ændrede records (på prisen) og c) Missing records
# (solgte biler), og opdatér databasen. De solgte biler skal ikke slettes men markeres som TRUE i sold.

library(DBI)
library(RMariaDB)
library(dplyr)

con <- dbConnect(MariaDB(),
                 db = "bilbasen",
                 host = "localhost",
                 user = "root",
                 password = Sys.getenv("MYSQL_PWD"),
                 port = 3306)


# Step 1: Byg kørsel II

#kørsel 1 hentes fra databasen: bilerne med deres pris, koblet på carid
#prisid   ikke med, den laver databasen selv
df_kørsel1 <- dbReadTable(con, "biler") %>%
  left_join(dbReadTable(con, "pris"), join_by(carid)) %>%
  select(-prisid)

#set.seed gør, at vi trækker de samme "tilfældige" biler hver gang
set.seed(47)

#kørsel II er scrapet dagen efter
df_kørsel2 <- df_kørsel1 %>%
  mutate(scrapedate = scrapedate + 1)

#5 biler forsvinder = solgt
solgte_id <- sample(df_kørsel2$carid, 5)
df_kørsel2 <- df_kørsel2 %>%
  filter(!carid %in% solgte_id)

#3 biler sættes 10.000 kr. ned
ændrede_id <- sample(df_kørsel2$carid, 3)
df_kørsel2 <- df_kørsel2 %>%
  mutate(pris = ifelse(carid %in% ændrede_id, pris - 10000, pris))

#2 nye biler: kopier af de to første rækker, med et carid der ikke findes
df_nye <- df_kørsel2 %>%
  slice(1:2) %>%
  mutate(carid = c(9999991, 9999992))

df_kørsel2 <- bind_rows(df_kørsel2, df_nye)


# Step 2: Tjek kørsel II

#2836 - 5 + 2 = 2833
nrow(df_kørsel2)

#2026-11-18
unique(df_kørsel2$scrapedate)

solgte_id
ændrede_id

# Step 3: Sammenlign kørsel II med databasen

#forrige kørsel hentes fra databasen: nyeste pris for hver bil, der ikke er solgt
#JOIN kobler viewet med biler på carid
df_forrige <- dbGetQuery(con, "
  SELECT s.carid, s.pris
  FROM seneste_pris s
  JOIN biler b ON s.carid = b.carid
  WHERE b.sold = FALSE")

#a) nye: i kørsel II, men ikke i databasen
df_nye_biler <- anti_join(df_kørsel2, df_forrige, join_by(carid))

#c) solgte: i databasen, men ikke i kørsel II
df_solgte <- anti_join(df_forrige, df_kørsel2, join_by(carid))

#b) ændrede: i begge, men prisen er forskellig
df_ændrede <- inner_join(df_kørsel2, df_forrige, join_by(carid), suffix = c("_ny", "_gammel")) %>%
  filter(pris_ny != pris_gammel)

#giver 2, 5 og 3
nrow(df_nye_biler)
nrow(df_solgte)
nrow(df_ændrede)

#og det skal være de samme id'er, som vi lavede om i trin 1
df_solgte$carid
df_ændrede %>% select(carid, pris_gammel, pris_ny)


# Step 4: Opdatér databasen

#a) nye biler: først ind i biler, så deres første pris ind i pris (fremmednøglen kræver, at bilen findes først)
dbWriteTable(con, "biler",
             df_nye_biler %>%
               select(carid, forhandler_id, link, model, variant, år, km, beskrivelse, email, telefon, sold),
             append = TRUE, row.names = FALSE)

dbWriteTable(con, "pris",
             df_nye_biler %>%
               select(carid, pris, scrapedate),
             append = TRUE, row.names = FALSE)

#b) ændrede priser: en NY række i pris med den nye dato. Den gamle pris bliver liggende, det er tidsserien
dbWriteTable(con, "pris",
             df_ændrede %>%
               select(carid, pris = pris_ny, scrapedate),
             append = TRUE, row.names = FALSE)

#c) solgte biler: slettes ikke, men markeres med sold = TRUE
#paste(collapse = ", ") samler de 5 id'er til én tekst, ligesom i scrapet
dbExecute(con, paste0("UPDATE biler SET sold = TRUE WHERE carid IN (",
                      paste(df_solgte$carid, collapse = ", "), ")"))

# Step 5: Tjek at databasen er opdateret

#biler: 2836 + 2 nye = 2838
dbGetQuery(con, "SELECT COUNT(*) FROM biler")

#pris: 2836 + 2 nye + 3 ændrede = 2841
dbGetQuery(con, "SELECT COUNT(*) FROM pris")

#solgte: 5
dbGetQuery(con, "SELECT COUNT(*) FROM biler WHERE sold = TRUE")

#prishistorik for de 3 ændrede: to rækker hver, gammel og ny pris
dbGetQuery(con, paste0("SELECT carid, pris, scrapedate FROM pris WHERE carid IN (",
                       paste(df_ændrede$carid, collapse = ", "), ") ORDER BY carid, scrapedate"))

#viewet viser den nye pris for de 3
dbGetQuery(con, paste0("SELECT * FROM seneste_pris WHERE carid IN (",
                       paste(df_ændrede$carid, collapse = ", "), ")"))

dbDisconnect(con)