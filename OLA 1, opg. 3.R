# =============================================================================
# OLA 1: Opgave 3 - Tilfældigheder og terninger
# =============================================================================
# Aktivere pakker
library(ggplot2)

#### --- Opgave 3.1: Funktion til terninger --- ####

# Lave terningen som en vektor med tallene 1-6
die <- 1:6

# Slå med terningen 25.000 gange
rolls <- sample(die, size = 25000, replace = TRUE)

# Tælle hvor mange 5'ere der er slået
number_of_fives <- sum(rolls == 5)

# Sandsynligheden for at slå en 5'er
probability_of_five <- number_of_fives / 25000

number_of_fives
probability_of_five



#### --- Opgave 3.2: Plot I --- ####

# Funktion der slår med 6 terninger og finder summen
roll_dice <- function() {
  sum(sample(die, size = 6, replace = TRUE))
}

# Slå 10.000 gange med de 6 terninger
results <- replicate(10000, roll_dice())

# Barplot af resultatet
results_df <- data.frame(sum = results)

ggplot(results_df, aes(x = sum)) +
  geom_bar(fill = "pink3") +
  theme_minimal() +
  labs(title = "Summen af 6 terninger - 10.000 slag",
       x = "Sum", y = "Antal")

#### --- Opgave 3.3: Plot II --- ####

# Slå 1.000.000 gange med de 6 terninger
results_million <- replicate(1000000, roll_dice())

# Barplot af resultatet
results_million_df <- data.frame(sum = results_million)

ggplot(results_million_df, aes(x = sum)) +
  geom_bar(fill = "pink3") +
  theme_minimal() +
  labs(title = "Summen af 6 terninger - 1.000.000 slag",
       x = "Sum", y = "Antal")



#### --- Opgave 3.4: Lav dine egne data --- ####

# Tallene der skal blandes
numbers <- c(1, 2, 3, 5, 6)

# Tilfældig rækkefølge af tallene
random_numbers <- sample(numbers)

# Første kolonne med tallene 2-6
column_one <- 2:6

# Sætte de to kolonner sammen i en matrix
cbind(column_one, random_numbers)