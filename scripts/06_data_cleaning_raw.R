#--------------------------------------#
# script for cleaning the raw dataset  #
#--------------------------------------#

# open packages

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
  tidyverse    # manipulação de strings
)

### SCRIPTS TO CLEAN MESS DATASET PER VARIABLE TYPE

# 0. Rename variables to match the codebook

# w0_id_a, w0_sexorn_q, w0_gest_idade_q, w0_nasc_peso_e, w0_parto_tipo_q, w0_apgar1_q, w0_apgar5_q, w0_mae_escol_q
# w0_mae_idade_q are the new names of the variables in the mess_dataset_10

# mess_dataset_10 <- mess_dataset_10 %>%
#  rename(
#    w0_id_a = id_participante,
#    w0_sexorn_q = sexo_rn,
#    w0_gest_idade_q = idade_gestacional_semanas,
#    w0_nasc_peso_e = peso_nasc_g,
#    w0_parto_tipo_q = tipo_parto,
#    w0_apgar1_q = apgar_1min,
#    w0_apgar5_q = apgar_5min,
#    w0_mae_escol_q = escolaridade_mae_anos,
#    w0_mae_idade_q = idade_mae_anos
#  )


# 1. Numeric variables 

## 1.1. Integers 

# vars_integer <- c()

# round(mess_dataset_10[vars_integer], 0)

# mess_dataset_10[vars_integer] <- lapply(mess_dataset_10[vars_integer], function(x) as.integer(round(x, 0)))

# glimpse(mess_dataset_10)


## 1.2. Doubles
# vars_double <- c()

# mess_dataset_10[vars_double] <- lapply(mess_dataset_10[vars_double], function(x) as.double(x))

# glimpse(mess_dataset_10)


# 2. Factor variables

## 2.1. Variables of interest

# cat_variables_int  <- c()

## 2.2. Apply as.factor() to the variables of interest

# mess_dataset_10[cat_variables_int] <- lapply(mess_dataset_10[cat_variables_int], as.factor)

# glimpse(mess_dataset_10)

## 2.3. Remove quotes from w0_id_a
# mess_dataset_10$w0_id_a <- gsub('"', '', mess_dataset_10$w0_id_a)

# glimpse(mess_dataset_10)

## 2.4. Remove - and join the last 4 digits of w0_id_a
# mess_dataset_10$w0_id_a <- gsub("-", "", mess_dataset_10$w0_id_a)

# glimpse(mess_dataset_10)

## 2.5. Remove quotes - instead of "SL20260469", SL20260469 and so on

# mess_dataset_10$w0_id_a <- gsub('"', '', mess_dataset_10$w0_id_a)

# glimpse(mess_dataset_10)

## 2.6 Remove the prefix SL from w0_id_a
# mess_dataset_10$w0_id_a <- gsub("SL", "", mess_dataset_10$w0_id_a)
# glimpse(mess_dataset_10)

# mess_dataset_10$w0_id_a <- as.numeric(mess_dataset_10$w0_id_a)

# glimpse(mess_dataset_10)

# ----------------------------------------------------------------- #

# 3. Check internal consistency, descriptive statistics, cross-validation,
# zero-inflated variables, and other relevant checks for the dataset before
# closing the cleaning process. This step is crucial to ensure that the dataset 
# is ready for analysis and that any remaining issues are identified and addressed.

## 3.1. Check for missing values in the dataset

# missing_values <- sapply(mess_dataset_10, function(x) sum(is.na(x)))
# missing_values 

## 3.2. Check for duplicates in the dataset

# duplicates <- mess_dataset_10[duplicated(mess_dataset_10), ]
# duplicates

## 3.3. Check for outliers in the dataset

# outliers <- sapply(mess_dataset_10[vars_integer], function(x) {
#    q1 <- quantile(x, 0.25, na.rm = TRUE)
#    q3 <- quantile(x, 0.75, na.rm = TRUE)
#    iqr <- q3 - q1
#    lower_bound <- q1 - 1.5 * iqr
#    upper_bound <- q3 + 1.5 * iqr
#    sum(x < lower_bound | x > upper_bound, na.rm = TRUE)
#    })
# outliers # number of outliers for each integer variable

## 3.4. Generate boxplots for two random variables to visualize the distribution and identify potential outliers

# boxplot_vars <- sample(vars_integer, 2)

# p_boxplot  <- ggplot(mess_dataset_10, aes_string(x = "1", y = boxplot_vars[1])) +
#    geom_boxplot() +
#    labs(title = paste("Boxplot of", boxplot_vars[1]), x = "", y = boxplot_vars[1]) +
#    theme_minimal()

# p_boxplot2  <- ggplot(mess_dataset_10, aes_string(x = "1", y = boxplot_vars[2])) +
#    geom_boxplot() +
#    labs(title = paste("Boxplot of", boxplot_vars[2]), x = "", y = boxplot_vars[2]) +
#    theme_minimal()

# p_boxplot
# p_boxplot2

## save boxplots as png files in the "plots" folder
### create a folder called "plots" in the root directory of the project if it doesn't exist
# if (!dir.exists(here("plots"))) {
#    dir.create(here("plots"))
# }

# png(here("plots", "boxplot1.png"))
# print(p_boxplot)
# dev.off()
#
# png(here("plots", "boxplot2.png"))
# print(p_boxplot2)
# dev.off()

## 3.5. Check for zero-inflated variables in the dataset

# zero_inflated <- sapply(mess_dataset_10[vars_integer], function(x) {

#    sum(x == 0, na.rm = TRUE) / length(x)
#    })

## zero_inflated # 0 proportion of zeros for each integer variable

## 3.6. Check for internal consistency between related variables in the dataset

# consistency_check <- mess_dataset_10 %>%
#    mutate(
#        gestational_age_weeks = w0_gest_idade_q,
#        birth_weight_kg = w0_nasc_peso_e / 1000
#    ) %>%
#    summarise(
#        mean_gestational_age = mean(gestational_age_weeks, na.rm = TRUE),
#        mean_birth_weight = mean(birth_weight_kg, na.rm = TRUE)
#    )

# consistency_check # mean gestational age and mean birth weight for the dataset

## conclusion consistency check 1: variables in biological plausible ranges

# consistency_check_2  <- mess_dataset_10 %>%
#    summarise(
#        gestational_age_valid = all(w0_gest_idade_q >= 20 & w0_gest_idade_q <= 45),
#        birth_weight_valid = all(w0_nasc_peso_e >= 500 & w0_nasc_peso_e <= 6000),
#        apgar_1min_valid = all(w0_apgar1_q >= 0 & w0_apgar1_q <= 10),
#        apgar_5min_valid = all(w0_apgar5_q >= 0 & w0_apgar5_q <= 10),
#        maternal_age_valid = all(w0_mae_idade_q >= 12 & w0_mae_idade_q <= 50),
#        maternal_education_valid = all(w0_mae_escol_q >= 0 & w0_mae_escol_q <= 17)
#    )

# consistency_check_2 # check if all variables are in biological plausible ranges

## conclusion consistency check 2: all variables are in biological plausible ranges

# 4. Generate summary statistics for the dataset and save as tables in plots

# summary_stats <- mess_dataset_10 %>%
#    summarise(
#        mean_gestational_age = mean(w0_gest_idade_q, na.rm = TRUE),
#        sd_gestational_age = sd(w0_gest_idade_q, na.rm = TRUE),
#        mean_birth_weight = mean(w0_nasc_peso_e, na.rm = TRUE),
#        sd_birth_weight = sd(w0_nasc_peso_e, na.rm = TRUE),
#        mean_apgar_1min = mean(w0_apgar1_q, na.rm = TRUE),
#        sd_apgar_1min = sd(w0_apgar1_q, na.rm = TRUE),
#        mean_apgar_5min = mean(w0_apgar5_q, na.rm = TRUE),
#        sd_apgar_5min = sd(w0_apgar5_q, na.rm = TRUE),
#        mean_maternal_age = mean(w0_mae_idade_q, na.rm = TRUE),
#        sd_maternal_age = sd(w0_mae_idade_q, na.rm = TRUE),
#        mean_maternal_education = mean(w0_mae_escol_q, na.rm = TRUE),
#        sd_maternal_education = sd(w0_mae_escol_q, na.rm = TRUE)
#    )

# summary_stats # summary statistics for the dataset

## save summary statistics as a table in the "plots" folder
# summary_stats_table <- summary_stats |> 
#    gt() |>
#    tab_header(
#        title = "Summary Statistics for Mess Dataset 10"
#    ) |>
#    fmt_number(
#        columns = everything(),
#        decimals = 2
#    )
#
# gtsave(summary_stats_table, here("plots", "summary_stats_table.html"))
#
## save as .pdf
#
# gtsave(summary_stats_table, here("plots", "summary_stats_table.pdf"))

# 5. Generate hash 256 for the cleaned dataset

## 5.1. Generate SHA-256 for mess dataset 10

# mess_dataset_10_hash <- openssl::sha256(serialize(mess_dataset_10, connection = NULL))
# mess_dataset_10_hash # SHA-256 hash for mess dataset 10
# sha256 90:fc:45:7b:93:9d:a6:a0:5b:bf:5a:7a:2f:ed:ed:b8:00:98:59:f3:f1:ed:21:0f:36:13:f1:c6:d7:45:89:d4 

SLZA0012026  <- mess_dataset_10

## 5.2. Generate SHA-256 for SLZA0012026 dataset 

# SLZA0012026_hash <- openssl::sha256(serialize(SLZA0012026, connection = NULL))
# SLZA0012026_hash # SHA-256 hash for SLZA0012026 dataset
# sha256 90:fc:45:7b:93:9d:a6:a0:5b:bf:5a:7a:2f:ed:ed:b8:00:98:59:f3:f1:ed:21:0f:36:13:f1:c6:d7:45:89:d4 

