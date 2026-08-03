# -------------------------------------------------------------------------
# Simulação, corrupção e limpeza de um banco de dados
# -------------------------------------------------------------------------

# Pacotes realmente utilizados
pacman::p_load(
  dplyr,
  tibble,
  stringr,
  haven,
  descr,
  skimr,
  kableExtra,
  gt,
  gtsummary,
  openssl
)

set.seed(2026)


# -------------------------------------------------------------------------
# 1. Codebook
# -------------------------------------------------------------------------

codebook_simulated <- tribble(
  ~variable,                      ~label,                           ~type,      ~format,    ~levels,                              ~missing_values,
  "id_participante",              "ID do Participante",             "character", "character", NA,                                   NA,
  "sexo_rn",                      "Sexo do Recém-Nascido",          "labelled",  "%.0f",      "(1) Masculino; (2) Feminino",          "NA = não informado",
  "idade_gestacional_semanas",    "Idade Gestacional (semanas)",    "numeric",   "%.1f",      NA,                                   "NA = não informado",
  "peso_nasc_g",                  "Peso ao Nascimento (g)",          "numeric",   "%.0f",      NA,                                   "NA = não informado",
  "tipo_parto",                   "Tipo de Parto",                   "labelled",  "%.0f",      "(1) Vaginal; (2) Cesárea",            "NA(a) = Não se aplica; NA = não informado",
  "apgar_1min",                   "Apgar aos 1 minuto",              "numeric",   "%.0f",      NA,                                   "NA = não informado",
  "apgar_5min",                   "Apgar aos 5 minutos",             "numeric",   "%.0f",      NA,                                   "NA = não informado",
  "escolaridade_mae_anos",        "Escolaridade da Mãe (anos)",     "numeric",   "%.0f",      NA,                                   "NA = não informado",
  "idade_mae_anos",               "Idade da Mãe (anos)",            "numeric",   "%.0f",      NA,                                   "NA = não informado"
)


# -------------------------------------------------------------------------
# 2. Função para gerar o banco original
# -------------------------------------------------------------------------

generate_dataset <- function(n = 1000, seed = 2026) {

  set.seed(seed)

  tibble(
    id_participante = sprintf("SL2026-%04d", seq_len(n)),

    sexo_rn = sample(
      c("Masculino", "Feminino"),
      size = n,
      replace = TRUE,
      prob = c(0.512, 0.488)
    ),

    idade_gestacional_semanas = round(
      rnorm(n, mean = 38.5, sd = 0.5),
      digits = 1
    ),

    peso_nasc_g = round(
      rnorm(n, mean = 3150, sd = 480),
      digits = 0
    ),

    tipo_parto = sample(
      c("Vaginal", "Cesárea", "Não se aplica"),
      size = n,
      replace = TRUE,
      prob = c(0.42, 0.55, 0.03)
    ),

    apgar_1min = pmin(
      10,
      pmax(0, round(rnorm(n, mean = 8.2, sd = 1.1)))
    ),

    apgar_5min = pmin(
      10,
      pmax(0, round(rnorm(n, mean = 9.2, sd = 0.7)))
    ),

    escolaridade_mae_anos = pmin(
      17,
      pmax(0, round(rnorm(n, mean = 9.4, sd = 3.6)))
    ),

    idade_mae_anos = pmin(
      45,
      pmax(14, round(rnorm(n, mean = 25.8, sd = 6.4)))
    )
  )
}


# -------------------------------------------------------------------------
# 3. Função para introduzir erros deliberados
# -------------------------------------------------------------------------

corrupt_dataset <- function(
    df,
    prop_missing = 0.05,
    prop_abbreviation = 0.05,
    prop_uppercase = 0.05,
    prop_weight_kg = 0.05,
    prop_decimal_age = 0.05,
    seed = 2027
) {

  set.seed(seed)

  n_obs <- nrow(df)

  missing_sexo <- runif(n_obs) < prop_missing
  missing_parto <- runif(n_obs) < prop_missing
  abbreviated_sexo <- runif(n_obs) < prop_abbreviation
  uppercase_text <- runif(n_obs) < prop_uppercase
  weight_in_kg <- runif(n_obs) < prop_weight_kg
  decimal_age <- runif(n_obs) < prop_decimal_age

  df %>%
    mutate(
      # Abreviações coerentes com a categoria original
      sexo_rn = case_when(
        abbreviated_sexo & sexo_rn == "Masculino" ~ "M",
        abbreviated_sexo & sexo_rn == "Feminino"  ~ "F",
        TRUE                                       ~ sexo_rn
      ),

      # Alteração indevida de caixa
      sexo_rn = if_else(
        uppercase_text,
        str_to_upper(sexo_rn),
        sexo_rn
      ),

      tipo_parto = if_else(
        uppercase_text,
        str_to_upper(tipo_parto),
        tipo_parto
      ),

      # Introdução de valores ausentes
      sexo_rn = if_else(
        missing_sexo,
        NA_character_,
        sexo_rn
      ),

      tipo_parto = if_else(
        missing_parto,
        NA_character_,
        tipo_parto
      ),

      # Parte dos pesos é registrada em kg
      peso_nasc_g = if_else(
        weight_in_kg,
        peso_nasc_g / 1000,
        peso_nasc_g
      ),

      # Idades que deveriam ser inteiras recebem casas decimais
      idade_mae_anos = if_else(
        decimal_age,
        idade_mae_anos + sample(
          c(0.2, 0.5, 0.8),
          size = n_obs,
          replace = TRUE
        ),
        idade_mae_anos
      )
    )
}

corrupted_dataset
# -------------------------------------------------------------------------
# 4. Funções auxiliares de padronização
# -------------------------------------------------------------------------

normalize_text <- function(x) {
  x %>%
    str_squish() %>%
    str_to_upper()
}


recode_sexo_rn <- function(x) {

  x_normalized <- normalize_text(x)

  case_when(
    x_normalized %in% c("M", "MASCULINO") ~ 1,
    x_normalized %in% c("F", "FEMININO")  ~ 2,
    TRUE                                  ~ NA_real_
  )
}


recode_tipo_parto <- function(x) {

  x_normalized <- normalize_text(x)

  case_when(
    x_normalized == "VAGINAL"                      ~ 1,
    x_normalized %in% c("CESÁREA", "CESAREA")      ~ 2,
    x_normalized %in% c(
      "NÃO SE APLICA",
      "NAO SE APLICA"
    )                                              ~ haven::tagged_na("a"),
    TRUE                                           ~ NA_real_
  )
}

df

# -------------------------------------------------------------------------
# 5. Função principal de limpeza
# -------------------------------------------------------------------------

clean_dataset <- function(df) {

  df %>%
    mutate(
      # Corrige pesos registrados em kg
      peso_nasc_g = case_when(
        peso_nasc_g > 0 & peso_nasc_g < 10 ~ peso_nasc_g * 1000,
        TRUE                               ~ peso_nasc_g
      ),

      # Padroniza formatos numéricos
      idade_gestacional_semanas = round(
        idade_gestacional_semanas,
        digits = 1
      ),

      peso_nasc_g = round(
        peso_nasc_g,
        digits = 0
      ),

      apgar_1min = round(
        apgar_1min,
        digits = 0
      ),

      apgar_5min = round(
        apgar_5min,
        digits = 0
      ),

      escolaridade_mae_anos = round(
        escolaridade_mae_anos,
        digits = 0
      ),

      idade_mae_anos = round(
        idade_mae_anos,
        digits = 0
      ),

      # Regras de domínio
      escolaridade_mae_anos = if_else(
        escolaridade_mae_anos %in% 0:17,
        escolaridade_mae_anos,
        NA_real_
      ),

      idade_mae_anos = if_else(
        idade_mae_anos %in% 14:45,
        idade_mae_anos,
        NA_real_
      ),

      apgar_1min = if_else(
        apgar_1min %in% 0:10,
        apgar_1min,
        NA_real_
      ),

      apgar_5min = if_else(
        apgar_5min %in% 0:10,
        apgar_5min,
        NA_real_
      ),

      # Recodificação das variáveis categóricas
      sexo_rn = recode_sexo_rn(sexo_rn),
      tipo_parto = recode_tipo_parto(tipo_parto),

      # Inclusão dos rótulos definidos no codebook
      sexo_rn = haven::labelled(
        sexo_rn,
        labels = c(
          Masculino = 1,
          Feminino = 2
        ),
        label = "Sexo do Recém-Nascido"
      ),

      tipo_parto = haven::labelled(
        tipo_parto,
        labels = c(
          Vaginal = 1,
          Cesárea = 2,
          `Não se aplica` = haven::tagged_na("a")
        ),
        label = "Tipo de Parto"
      )
    )
}


# -------------------------------------------------------------------------
# 6. Execução do pipeline
# -------------------------------------------------------------------------

original_dataset <- generate_dataset(
  n = 1000,
  seed = 2026
)

original_dataset

freq(original_dataset$sexo_rn)

mess_dataset <- corrupt_dataset(
  original_dataset,
  seed = 2027
)

skim(mess_dataset$idade_mae_anos)
mess_dataset  |> 
    select(idade_mae_anos) |>
    summary()

# to count how much observations in idade_mae_anos are not integers

mess_dataset  |> 
    select(idade_mae_anos) |>
    filter(idade_mae_anos %% 1 != 0) |>
    nrow()

cleaned_dataset <- clean_dataset(
  mess_dataset
)

mess_dataset

# -------------------------------------------------------------------------
# 7. Banco reduzido para demonstração
# -------------------------------------------------------------------------

set.seed(2028)

mess_dataset_10 <- mess_dataset %>%
  slice_sample(n = 10)

cleaned_dataset_10 <- clean_dataset(
  mess_dataset_10
)

mess_dataset_10

unique(mess_dataset_10$w0_id_a)
# -------------------------------------------------------------------------
# 8. Inspeção dos resultados
# -------------------------------------------------------------------------

print(mess_dataset_10)

print(cleaned_dataset_10)

mess_dataset_10



