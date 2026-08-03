#--------------------------------#
# script to incorporate new data into the canonical dataset
#--------------------------------#

# load packages

pacman::p_load(
  here,       # caminhos relativos
  dplyr,      # manipulação de dados
  tibble,
  openssl,    # hash SHA-256
  jsonlite,   # log em JSON
  readr,
  stringr,
  skimr,
  descr,
  kableExtra,
  gt, 
  gtsummary,
  lubridate, 
  tidyverse,
  rio    # manipulação de strings
)

# 0. New data to be incorporated into the canonical dataset
## 0.1. 10 observations for each variable: UPC, BMI, systolic and diastolic blood pressure, LDL-C cholesterol
### 0.1.1. Generate new data at a random, but realistic, using the same IDs of the canonical dataset

# [1] "SL2026-0469" "SL2026-0643" "SL2026-0369" "SL2026-0110" "SL2026-0331"
# [6] "SL2026-0266" "SL2026-0157" "SL2026-0574" "SL2026-0081" "SL2026-0050

new_data_set  <- tibble(
  id = c("SL2026-0469", "SL2026-0643", "SL2026-0369", "SL2026-0110", "SL2026-0331",
         "SL2026-0266", "SL2026-0157", "SL2026-0574", "SL2026-0081", "SL2026-0050"),
  bmi = c(22.5, 24.0, 23.5, 25.0, 26.5, 21.0, 27.0, 28.5, 29.0, 30.5),
  sbp = c(120, 130, 125, 135, 140, 115, 145, 150, 155, 160),
  dbp = c(80, 85, 82, 88, 90, 78, 92, 95, 98, 100),
  ldlc = c(100, 110, 105, 115, 120, 95, 125, 130, 135, 140)
)

# 1. Incorporate new data into the canonical dataset SLZA0012026 

SLZA0012026 <- SLZA0012026  |> 
    left_join(new_data_set, by = c("w0_id_a" = "id"))

SLZA0012026  # canonical dataset with new data incorporated

# 2. Rename the new variables according to the naming convention of the canonical dataset

# bmi is measure
# sbp is clinical
# dbp is clinical
# ldlc is laboratory


glimpse(SLZA0012026)  # glimpse of the canonical dataset with new data incorporated and renamed
