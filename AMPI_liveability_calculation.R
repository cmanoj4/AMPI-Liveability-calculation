# ======================================================
# Livability Indicators - Simulated Data Preparation
# Author: Manoj Chandrabose
# Date: 18/11/2025
# ======================================================

# ======================================================
# Livability Indicators - Simulation, Normalization, AMPI Calculation
# ======================================================

# --- Load required libraries ---
library(dplyr)
library(tidyr)
library(data.table)

# --- Simulate data ---
simulate_livability_data <- function(year, n = 400) {
  set.seed(year)
  df <- data.frame(
    id = 1:n,
    DweDens = runif(n, 10, 100),
    StCon = runif(n, 1, 5),
    DLS = runif(n, 0, 1),
    SII = rnorm(n, 1000, 200),
    Transport = runif(n, 0, 10),
    POS = runif(n, 0, 5),
    employment = runif(n, 0, 1),
    HousingStress = runif(n, 0, 1)
  )
  names(df)[-1] <- paste0(names(df)[-1], "_", year)
  return(df)
}

# Generate datasets individually
indicators_2018 <- simulate_livability_data(2018)
indicators_2021 <- simulate_livability_data(2021)

# Merge manually using dplyr::left_join
Analytical_suburbs <- indicators_2018 %>%
  left_join(indicators_2021, by = "id") 



# --- Reshape to long format ---
Analytical_suburbs_long <- Analytical_suburbs %>%
  pivot_longer(
    cols = -id,
    names_to = c(".value", "year"),
    names_sep = "_"
  ) %>%
  arrange(id, year)

# --- AMPI Normalization Function ---
normalize_ampi <- function(df, indicator, polarity = "positive") {
  overall_min_val <- min(df[[indicator]], na.rm = TRUE)
  overall_max_val <- max(df[[indicator]], na.rm = TRUE)
  delta <- (overall_max_val - overall_min_val) / 2
  mean_2018 <- mean(df[[indicator]][df$year == "2018"], na.rm = TRUE)
  min_val <- mean_2018 - delta
  max_val <- mean_2018 + delta
  
  if (polarity == "positive") {
    normalized <- ((df[[indicator]] - min_val) / (max_val - min_val)) * 60 + 70
  } else {
    normalized <- ((max_val - df[[indicator]]) / (max_val - min_val)) * 60 + 70
  }
  
  normalized_col <- paste0("Normalized_", indicator)
  df[[normalized_col]] <- normalized
  
  return(df)
}

# --- Normalize all indicators ---
positive_indicators <- c("DweDens", "StCon", "DLS", "SII", "Transport", "employment")
negative_indicators <- c("POS", "HousingStress")

for (ind in positive_indicators) {
  Analytical_suburbs_long <- normalize_ampi(Analytical_suburbs_long, ind, polarity = "positive")
}

for (ind in negative_indicators) {
  Analytical_suburbs_long <- normalize_ampi(Analytical_suburbs_long, ind, polarity = "negative")
}

# --- Check normalized means for 2018 (optional) ---
mean_normalized_2018 <- sapply(
  c(positive_indicators, negative_indicators),
  function(ind) mean(Analytical_suburbs_long[[paste0("Normalized_", ind)]][Analytical_suburbs_long$year == "2018"], na.rm = TRUE)
)
mean_normalized_2018

# --- Reshape back to wide format ---
Analytical_suburbs_wide <- Analytical_suburbs_long %>%
  pivot_wider(
    id_cols = id,
    names_from = year,
    values_from = c(DweDens, StCon, DLS, SII, Transport, POS, employment, HousingStress,
                    Normalized_DweDens, Normalized_StCon, Normalized_DLS, Normalized_SII,
                    Normalized_Transport, Normalized_employment, Normalized_POS, Normalized_HousingStress)
  )

# --- Composite AMPI calculation ---
calculate_mpi <- function(data, indicator_columns) {
  Ma_z <- rowMeans(data[, indicator_columns], na.rm = TRUE)
  StD_z <- apply(data[, indicator_columns], 1, sd, na.rm = TRUE)
  cv <- StD_z / Ma_z
  MPI <- Ma_z * (1 - cv^2)
  return(MPI)
}

# Columns for AMPI by year
get_columns <- function(year) {
  paste0("Normalized_", c("DweDens", "StCon", "DLS", "SII", "Transport", "employment", "POS", "HousingStress"), "_", year)
}

# Apply AMPI calculation
Analytical_suburbs_wide <- Analytical_suburbs_wide %>%
  mutate(
    ULI_AMPI_2018 = calculate_mpi(., get_columns("2018")),
    ULI_AMPI_2021 = calculate_mpi(., get_columns("2021"))
  )
