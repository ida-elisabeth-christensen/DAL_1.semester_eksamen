# =============================================================================
# OLA 3: Opgave 4 – Stabilitet i jeres forbrugertillidsindikator
# =============================================================================
# OBS: kør først "OLA 3, opg. 1.R". Scriptet bruger objekter derfra (fx y, df_kvartal, col_names,
# samlet_indikator_forbrug og kombinationer).


#### --- Opgave 4.1: Test af model fra opgave 1 --- ####
# Undersøg stabiliteten af jeres fundne indikator fra opgave 1. Giv en grundig forklaring på opsætning
# til at undersøge stabiliteten.
source("OLA 3, opg. 1.R")

# Step 1: Funktion: adj. R² i et vindue
#Vi bruger samme X og y som i opgave 1, og tester hvor stabil hver kombination er
#Adj. R² for alle 2047 kombinationer i de kvartaler der er med i et vindue
adj_r2_vindue <- function(raekker) {
  sapply(kombinationer, function(k) {
    summary(lm(y[raekker] ~ samlet_indikator_forbrug[[k]][raekker]))$adj.r.squared
  })
}

# Step 2: De fire slags vinduer
#Fire slags vinduer: 24 + 24 + 24 + 12 = 84 kørsler
vinduer_1 <- lapply(1:24, function(i) (i + 1):106)        #fjern de første i kvartaler
vinduer_2 <- lapply(1:24, function(i) 1:(106 - i))        #fjern de sidste i kvartaler
vinduer_3 <- lapply(1:24, function(i) i:(i + 81))         #rullende vindue på 82 kvartaler
vinduer_4 <- lapply(1:12, function(k) (k + 1):(106 - k))  #fjern k fra begge ender

# Step 3: Kør alle regressioner
adj_loop <- lapply(list(vinduer_1, vinduer_2, vinduer_3, vinduer_4),
                   function(v) t(sapply(v, adj_r2_vindue)))

# Step 4: Gennemsnit
#Gennemsnit pr. loop, og så gennemsnittet af de fire loop
gns_pr_loop <- sapply(adj_loop, colMeans)
samlet_gns  <- rowMeans(gns_pr_loop)

# Step 5: Vinderen og DI-FTI
#Vinderen og DI-FTI
names(which.max(samlet_gns))
sort(samlet_gns, decreasing = TRUE)[1:10]
rank(-samlet_gns)[["F4.F9.F7.F10.F12.F13"]]   #placering af vores bedste
samlet_gns[["F2.F4.F9.F10"]]                  #DI-FTI

