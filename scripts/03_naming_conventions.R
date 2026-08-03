#--------------------------------------#
# script for naming conventions of the canonical dataset  #
#--------------------------------------#    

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
  tidyverse    # manipulação de strings
)

# --------------------------------- #

# 0. Name of a full variable according to the naming convention

## 1. Convention n.1 - wave identifier: w0, w1, w2, w3, w_n...
## 2. Convention n.2 - variable identifier: id, sexorn, gest_idade, nasc_peso, parto_tipo, apgar1, apgar5, mae_escol, mae_idade
## 3. Convention n.3 - variable type: q (questionnaire), e (exam), l (laboratory), m (measurement), s (sensitive) 
## 4. Convention n.4 - variable suffix: _q, _e, _l, _m, _s
## 5. Convention n.5 - separator: _

### RULE 1. VARIABLES NAME SHOULD MATCH WITH THE QUESTIONNAIRE OR INSTRUMENT OF DATA COLLECTION 
### RULE 2. IF NOT, SHOULD BE TRANSLATED TO THE STANDARDIZED NAMING CONVENTION IN THE CANONICAL CODEBOOK

#### EXAMPLE TO BUILD A FULL VARIABLE NAME ACCORDING TO THE NAMING CONVENTION:

# var_name <- paste0("w0", "_", "variable_name", "_", "q") # w0_id_q

#### SEXORN CORRECT FOR WAVE 2 
sexorn_corrected  <- paste0("w2", "_", "sexorn", "_", "q") 
sexorn_corrected # w2_sexorn_q

########################################

# 1. Convention n.1 - wave identifier: w0, w1, w2, w3, w_n...

waves_names  <- c("w0", "w1", "w2", "w3", "w4", "wn")

waves_descriptions <- c("baseline", "follow-up 1", "follow-up 2", "follow-up 3", "follow-up 4", "follow-up n")

## 1.1. Table of waves

waves_table <- tibble(
  wave_id = waves_names,
  wave_description = waves_descriptions
)

waves_table

# 3. Convention n.3 - variable type: q (questionnaire), e (exam), l (laboratory), m (measurement), s (sensitive)

descriptors_names <- c("q", "e", "l", "m", "s", "a", "d")

descriptors_descriptions  <- c("questionario", "exame"
                    , "laboratorio", "medida", "sensivel", "administrativo", "derivada")

## 3.1. Table of variable types

descriptors_table <- tibble(
  descriptor_id = descriptors_names,
  descriptor_description = descriptors_descriptions
)

descriptors_table

# join waves_table and descriptors_table

join_metadata <- tidyr::crossing(waves_table, descriptors_table)
join_metadata

export(join_metadata, here("data", "dictionary", "join_metadata.csv"))
