#----------------------------------------#
# script to generate a data dictionary for the canonical dataset
#----------------------------------------#  

# load packages
install.packages("pacman")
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

# variables of interest

variables_of_interest <- c("w0_id_a", "w0_sexorn_q", "w0_gest_idade_q", "w0_nasc_peso_e", "w0_parto_tipo_q",
                           "w0_apgar1_q", "w0_apgar5_q", "w0_mae_escol_q", "w0_mae_idade_q")

# description of variables 

description_of_variables <- c("ID do participante", "Sexo do recém-nascido", "Idade gestacional em semanas",
                              "Peso ao nascer em gramas", "Tipo de parto", "Apgar no 1º minuto",
                              "Apgar no 5º minuto", "Escolaridade da mãe em anos", "Idade da mãe em anos")

# measurement unit

measurement_variables  <- c("numeric", "factor", "numeric", "numeric", "factor",
                            "numeric", "numeric", "numeric", "numeric")


# allowed values

allowed_values <- c("000 - 1000", "1 = masculino, 2 = feminino", "0 - 42", "500 - 5000", "1 = vaginal, 2 = cesárea", "0 - 10", "0 - 10", "1-10", "14 - 45")

# full description of variables

full_description_of_variables <- c("Identificador único do participante no estudo",
                                     "Sexo do recém-nascido, sendo 1 para masculino e 2 para feminino",
                                     "Idade gestacional em semanas, medida a partir da data da última menstruação ou por ultrassonografia",
                                     "Peso ao nascer em gramas, medido na primeira hora após o nascimento",
                                     "Tipo de parto, sendo 1 para vaginal e 2 para cesárea",
                                     "Apgar no 1º minuto, pontuação de 0 a 10, avaliada pelo profissional de saúde",
                                     "Apgar no 5º minuto, pontuação de 0 a 10, avaliada pelo profissional de saúde",
                                     "Escolaridade da mãe em anos completos de estudo, medida no momento do parto",
                                     "Idade da mãe em anos completos, medida no momento do parto")

# create data dictionary    

data_dictionary <- tibble(
  description = description_of_variables,
  variable = variables_of_interest,
  measurement_unit = measurement_variables,
  allowed_values = allowed_values,
  full_description = full_description_of_variables
)

if (!dir.exists(here("data", "dictionary"))) {
  dir.create(here("data", "dictionary"))
}

data_dictionary
export(data_dictionary, here("data", "dictionary", "data_dictionary.csv"))
