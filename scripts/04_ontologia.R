# -------------------------------- #
# script to generate ontology for the canonical dataset #
# -------------------------------- #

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
  rio, 
  gtsummary,
  lubridate, 
  tidyverse    # manipulação de strings
)

# 0. Generate ontology for the canonical dataset SLZA0022026

ontologia_guia <- tribble(
  ~Dimensao,       ~Tag,        ~Posicao, ~Significado,                         ~Exemplo_Sintaxe,
  "Entidade",      "meta_",     "Prefixo", "Dados de desenho do estudo/contexto", "meta_cidade, meta_ano",
  "Entidade",      "m_",        "Prefixo", "Mãe",                                 "m_idade_cont, m_escol_cat",
  "Entidade",      "r_",        "Prefixo", "Recém-nascido / Criança",             "r_pesonasc_cont, r_sexo",
  "Entidade",      "f_",        "Prefixo", "Família / Domicílio",                "f_renda_cont, f_habitacao",
  "Entidade",      "e_",        "Prefixo", "Evento / Procedimento (Parto)",       "e_parto_tipo, e_parto_risco",
  "Status/Flag",   "fl_",       "Prefixo", "Indicador Lógico / Binário (0/1)",    "fl_m_diab_gest, fl_r_obito",
  "Tipo/Escala",   "_cont",     "Sufixo",  "Variável Numérica Contínua",          "r_pesonasc_cont, m_idade_cont",
  "Tipo/Escala",   "_cat",      "Sufixo",  "Variável Categorizada / Ordinal",     "r_pesonasc_cat, m_idade_cat",
  "Chave/Data",    "_id",       "Sufixo",  "Identificador / Chave Primária",      "id_rn, id_mae",
  "Chave/Data",    "_dt",       "Sufixo",  "Data no formato ISO (YYYY-MM-DD)",    "r_nasc_dt, e_parto_dt"
)

# Imprime o guia estruturado
print(ontologia_guia, n = 20)

# 1. Dataset SLZA0022026

n_total   <- 2000
n_por_ano <- 1000
anos      <- c(1997, 2013)
cidades   <- c("SLZ", "PEL", "RP")

# ---- 2. Estrutura base + sociodemográficas ----------------------------------
df <- tibble(
  id     = 1:n_total,
  ano    = rep(anos, each = n_por_ano),
  cidade = sample(cidades, n_total, replace = TRUE)
) |>
  mutate(
    maternidade = case_when(
      cidade == "SLZ" ~ sample(c("A1", "A2", "A3"), n(), replace = TRUE),
      cidade == "PEL" ~ sample(c("B1", "B2", "B3"), n(), replace = TRUE),
      cidade == "RP"  ~ sample(c("C1", "C2", "C3"), n(), replace = TRUE)
    ),
    idade_mae = round(pmax(18, pmin(45, rnorm(n(), mean = 28, sd = 6)))),
    idade_mae_categorica = cut(
      idade_mae,
      breaks = c(0, 20, 30, 40, 100),
      labels = c("18-20", "21-30", "31-40", ">40"),
      include.lowest = TRUE
    ),
    renda_mae_reais = case_when(
      ano == 1997 ~ round(exp(rnorm(n(), mean = 6.5, sd = 0.8)), 2),
      ano == 2013 ~ round(exp(rnorm(n(), mean = 7.8, sd = 0.9)), 2)
    ),
    salario_minimo = case_when(ano == 1997 ~ 120, ano == 2013 ~ 678),
    renda_mae_quintis_sm = case_when(
      renda_mae_reais < salario_minimo     ~ "< 1 SM",
      renda_mae_reais < salario_minimo * 2 ~ "1-2 SM",
      renda_mae_reais < salario_minimo * 3 ~ "2-3 SM",
      renda_mae_reais < salario_minimo * 5 ~ "3-5 SM",
      TRUE                                 ~ "> 5 SM"
    ),
    mae_solteira = ifelse(
      renda_mae_reais < salario_minimo * 2,
      sample(c(TRUE, FALSE), n(), replace = TRUE, prob = c(0.45, 0.55)),
      sample(c(TRUE, FALSE), n(), replace = TRUE, prob = c(0.20, 0.80))
    )
  ) |>
  select(-salario_minimo)

# ---- 3. Antropometria materna -----------------------------------------------
df <- df |>
  mutate(
    peso_mae_pre_gestacao_kg = round(
      pmax(45, pmin(120, rnorm(n(), mean = 65, sd = 12))), 1
    ),
    peso_mae_pos_gestacao_kg = round(
      peso_mae_pre_gestacao_kg + rnorm(n(), mean = 12, sd = 4), 1
    ),
    peso_mae_categoria = cut(
      peso_mae_pre_gestacao_kg,
      breaks = c(0, 50, 65, 80, 200),
      labels = c("Baixo peso", "Normal", "Sobrepeso", "Obesidade"),
      include.lowest = TRUE
    )
  )

# ---- 4. Pré-natal -----------------------------------------------------------
df <- df |>
  mutate(
    salario_minimo = case_when(ano == 1997 ~ 120, ano == 2013 ~ 678),
    prob_prenatal = case_when(
      ano == 1997 & renda_mae_reais < salario_minimo     ~ 0.35,
      ano == 1997 & renda_mae_reais < salario_minimo * 3 ~ 0.55,
      ano == 1997                                        ~ 0.70,
      ano == 2013 & renda_mae_reais < salario_minimo     ~ 0.60,
      ano == 2013 & renda_mae_reais < salario_minimo * 3 ~ 0.80,
      ano == 2013                                        ~ 0.90
    ),
    prenatal_6_consultas_12sem =
      ifelse(runif(n()) < prob_prenatal, "Sim", "Não")
  ) |>
  select(-prob_prenatal, -salario_minimo)

# ---- 5. Comorbidades gestacionais -------------------------------------------
df <- df |>
  mutate(
    imc_pre = peso_mae_pre_gestacao_kg / (1.62^2),
    prob_diabetes = case_when(
      idade_mae >= 35 & imc_pre >= 25 ~ 0.15,
      idade_mae >= 35                 ~ 0.10,
      imc_pre >= 25                   ~ 0.08,
      TRUE                            ~ 0.03
    ),
    diabetes_gestacional =
      ifelse(runif(n()) < prob_diabetes, "Sim", "Não"),
    prob_hipertensao = case_when(
      idade_mae >= 35 & imc_pre >= 25            ~ 0.12,
      idade_mae >= 35                            ~ 0.08,
      imc_pre >= 25 &
        prenatal_6_consultas_12sem == "Não"      ~ 0.10,
      imc_pre >= 25                              ~ 0.05,
      prenatal_6_consultas_12sem == "Não"        ~ 0.05,
      TRUE                                       ~ 0.02
    ),
    hipertensao_gestacional =
      ifelse(runif(n()) < prob_hipertensao, "Sim", "Não"),
    prob_preeclampsia = case_when(
      hipertensao_gestacional == "Sim" & idade_mae >= 35 ~ 0.20,
      hipertensao_gestacional == "Sim"                   ~ 0.12,
      idade_mae >= 35 & imc_pre >= 25                    ~ 0.05,
      TRUE                                               ~ 0.02
    ),
    pre_eclampsia =
      ifelse(runif(n()) < prob_preeclampsia, "Sim", "Não"),
    eclampsia = ifelse(
      pre_eclampsia == "Sim" & runif(n()) < 0.05, "Sim", "Não"
    )
  ) |>
  select(-imc_pre, -prob_diabetes, -prob_hipertensao, -prob_preeclampsia)

# ---- 6. Parto ---------------------------------------------------------------
df <- df |>
  mutate(
    n_comorbidades =
      (diabetes_gestacional == "Sim") +
      (hipertensao_gestacional == "Sim") +
      (pre_eclampsia == "Sim") +
      (eclampsia == "Sim"),
    prob_alto_risco = case_when(
      n_comorbidades >= 2 ~ 0.80,
      n_comorbidades == 1 ~ 0.45,
      idade_mae >= 35     ~ 0.30,
      TRUE                ~ 0.15
    ),
    gravidade_parto = ifelse(
      runif(n()) < prob_alto_risco, "Alto risco", "Baixo risco"
    ),
    prob_cesariana = case_when(
      eclampsia == "Sim"               ~ 0.95,
      pre_eclampsia == "Sim"           ~ 0.75,
      diabetes_gestacional == "Sim" &
        hipertensao_gestacional == "Sim" ~ 0.60,
      gravidade_parto == "Alto risco"  ~ 0.50,
      idade_mae >= 40                  ~ 0.45,
      idade_mae < 20                   ~ 0.40,
      TRUE                             ~ 0.25
    ),
    tipo_parto =
      ifelse(runif(n()) < prob_cesariana, "Cesárea", "Normal")
  ) |>
  select(-n_comorbidades, -prob_alto_risco, -prob_cesariana)

# ---- 7. Desfechos neonatais -------------------------------------------------
df <- df |>
  mutate(
    peso_ao_nascer_kg = case_when(
      pre_eclampsia == "Sim" & eclampsia == "Sim" ~
        round(pmax(1.8, rnorm(n(), mean = 2.4, sd = 0.4)), 2),
      pre_eclampsia == "Sim" ~
        round(pmax(1.8, rnorm(n(), mean = 2.7, sd = 0.5)), 2),
      diabetes_gestacional == "Sim" ~
        round(pmax(2.0, rnorm(n(), mean = 3.5, sd = 0.6)), 2),
      peso_mae_pre_gestacao_kg < 50 ~
        round(pmax(1.8, rnorm(n(), mean = 2.6, sd = 0.5)), 2),
      peso_mae_pre_gestacao_kg >= 80 ~
        round(pmin(4.5, rnorm(n(), mean = 3.6, sd = 0.7)), 2),
      TRUE ~
        round(pmax(1.8, pmin(4.5, rnorm(n(), mean = 3.2, sd = 0.6))), 2)
    ),
    baixo_peso_ao_nascer =
      ifelse(peso_ao_nascer_kg < 2.5, "Sim", "Não"),
    prob_complicacoes = case_when(
      peso_ao_nascer_kg < 2.0 & pre_eclampsia == "Sim" ~ 0.80,
      peso_ao_nascer_kg < 2.0                          ~ 0.60,
      pre_eclampsia == "Sim"                           ~ 0.45,
      diabetes_gestacional == "Sim"                    ~ 0.35,
      gravidade_parto == "Alto risco"                  ~ 0.30,
      tipo_parto == "Cesárea" &
        gravidade_parto == "Alto risco"                ~ 0.25,
      TRUE                                             ~ 0.08
    ),
    complicacoes_neonatais =
      ifelse(runif(n()) < prob_complicacoes, "Sim", "Não"),
    prob_obito = case_when(
      peso_ao_nascer_kg < 1.5 ~ 0.15,
      peso_ao_nascer_kg < 2.0 &
        complicacoes_neonatais == "Sim" ~ 0.08,
      complicacoes_neonatais == "Sim"   ~ 0.03,
      TRUE                              ~ 0.001
    ),
    obito_neonatal_precoce =
      ifelse(runif(n()) < prob_obito, "Sim", "Não")
  ) |>
  select(-prob_complicacoes, -prob_obito)

# ---- 8. Missings (MCAR) -----------------------------------------------------
# Correção: aplicar a função diretamente no pipe (o df entra como 1o argumento).
# A ordem das chamadas é preservada porque cada sample() consome o gerador.
introduzir_missings <- function(df, col, pct = 0.02) {
  n_miss <- round(nrow(df) * pct)
  idx <- sample(seq_len(nrow(df)), size = n_miss, replace = FALSE)
  df[[col]][idx] <- NA
  df
}

df <- df |>
  introduzir_missings("renda_mae_reais",            0.04) |>
  introduzir_missings("peso_mae_pre_gestacao_kg",   0.03) |>
  introduzir_missings("diabetes_gestacional",       0.02) |>
  introduzir_missings("hipertensao_gestacional",    0.02) |>
  introduzir_missings("pre_eclampsia",              0.02) |>
  introduzir_missings("prenatal_6_consultas_12sem", 0.03) |>
  introduzir_missings("peso_ao_nascer_kg",          0.02) |>
  introduzir_missings("complicacoes_neonatais",     0.02)

# ---- 9. Versão ROTULADA (preserva o dataset original) -----------------------
ordem <- c(
  "id", "ano", "cidade", "maternidade",
  "idade_mae", "idade_mae_categorica",
  "renda_mae_reais", "renda_mae_quintis_sm", "mae_solteira",
  "peso_mae_pre_gestacao_kg", "peso_mae_pos_gestacao_kg",
  "peso_mae_categoria", "prenatal_6_consultas_12sem",
  "diabetes_gestacional", "hipertensao_gestacional",
  "pre_eclampsia", "eclampsia", "gravidade_parto", "tipo_parto",
  "peso_ao_nascer_kg", "baixo_peso_ao_nascer",
  "complicacoes_neonatais", "obito_neonatal_precoce"
)

df_rotulado <- df |>
  mutate(
    idade_mae_categorica = as.character(idade_mae_categorica),
    peso_mae_categoria   = as.character(peso_mae_categoria),
    mae_solteira         = ifelse(mae_solteira, "Sim", "Não")
  ) |>
  select(all_of(ordem)) |>
  arrange(ano, cidade, id)

# introduce noise/mess in observations (messy dataset)

SLZA0022026  <- df_rotulado

# Messy dataset with deliberate errors introduced

SLZA0022026_messy <- SLZA0022026 |>
  mutate(
    idade_mae = ifelse(runif(n()) < 0.05, idade_mae + sample(-3:3, n(), replace = TRUE), idade_mae),
    peso_mae_pre_gestacao_kg = ifelse(runif(n()) < 0.05, peso_mae_pre_gestacao_kg + sample(-5:5, n(), replace = TRUE), peso_mae_pre_gestacao_kg),
    peso_ao_nascer_kg = ifelse(runif(n()) < 0.05, peso_ao_nascer_kg + sample(-1:1, n(), replace = TRUE), peso_ao_nascer_kg),
    tipo_parto = ifelse(runif(n()) < 0.05, sample(c("Cesárea", "Normal"), n(), replace = TRUE), tipo_parto),
    diabetes_gestacional = ifelse(runif(n()) < 0.05, sample(c("Sim", "Não"), n(), replace = TRUE), diabetes_gestacional),
    hipertensao_gestacional = ifelse(runif(n()) < 0.05, sample(c("Sim", "Não"), n(), replace = TRUE), hipertensao_gestacional),
    pre_eclampsia = ifelse(runif(n()) < 0.05, sample(c("Sim", "Não"), n(), replace = TRUE), pre_eclampsia),
    eclampsia = ifelse(runif(n()) < 0.05, sample(c("Sim", "Não"), n(), replace = TRUE), eclampsia),
    complicacoes_neonatais = ifelse(runif(n()) < 0.05, sample(c("Sim", "Não"), n(), replace = TRUE), complicacoes_neonatais),
    obito_neonatal_precoce = ifelse(runif(n()) < 0.05, sample(c("Sim", "Não"), n(), replace = TRUE), obito_neonatal_precoce)
  )

# 3. Apply the ontology to the messy dataset through an automated function that checks variable names and types, ensuring they conform to the defined ontology. This function will also generate a report of any discrepancies found.

ontology_function  <- function(df) {
    if (!all(grepl("^(meta_|m_|r_|f_|e_|fl_)", names(df)))) {
        warning("Some variable names do not conform to the ontology prefixes.")
    }
    if (!all(grepl("(_cont|_cat|_id|_dt)$", names(df)))) {
        warning("Some variable names do not conform to the ontology suffixes.")
    }
    return(df)
}

ontologized_dataset <- ontology_function(SLZA0022026_messy)

glimpse(ontologized_dataset)

## 4. Diagnose the dataset

diagnostico_banco <- tibble(
  var_original = colnames(ontologized_dataset),
  tipo_r = map_chr(ontologized_dataset, ~ class(.x)[1]),
  n_unicos = map_int(ontologized_dataset, ~ n_distinct(.x, na.rm = TRUE)),
  pct_na = map_dbl(ontologized_dataset, ~ round(mean(is.na(.x)) * 100, 1)),
  exemplo_valores = map_chr(ontologized_dataset, ~ paste(head(unique(na.omit(.x)), 3), collapse = ", "))
)  |> 
  # Identificação automática prévia baseada na cardinalidade (n_unicos)
  mutate(
    sugestao_tipo = case_when(
      tipo_r %in% c("Date", "POSIXct") ~ "Data/Hora",
      n_unicos == 2 ~ "Binário (Flag)",
      n_unicos > 2 & n_unicos <= 10 ~ "Categórica (Poucos níveis)",
      n_unicos > 10 & tipo_r %in% c("numeric", "integer") ~ "Contínua",
      TRUE ~ "Texto/ID"
    )
  )

print(diagnostico_banco, n = Inf)

## 5. Apply the ontology to the dataset and save it as a CSV file

autonomo_ontologia_5k <- function(df) {
  
  # Lista generica de palavras-chave para identificar SUJEITO
  # (Você só define estas 4 linhas uma vez para o banco INTEIRO)
  kw_mae   <- "mae|materna|gestan|gravid|prenatal|puerper"
  kw_rn    <- "recem|nascer|bebe|rn|neonat|cria|infan|filho"
  kw_fam   <- "renda|domicil|habit|famili|casa|morad"
  kw_parto <- "parto|cesar|vaginal|nasci"

  colunas <- colnames(df)
  
  novos_nomes <- map2_chr(colunas, df, function(nome_col, vetor) {
    
    # 1. Extrai o Label da variável (se existir) ou usa o próprio nome
    label_var <- attr(vetor, "label")
    texto_base <- if (!is.null(label_var)) as.character(label_var) else nome_col
    texto_clean <- str_to_lower(iconv(texto_base, to = "ASCII//TRANSLIT"))
    
    # 2. Diagnóstico ESTATÍSTICO do Dado (Zero digitação de nome)
    n_unicos  <- n_distinct(vetor, na.rm = TRUE)
    classe    <- class(vetor)[1]
    is_id     <- str_detect(nome_col, "^id$|^id_|_id$|cod|chave")
    is_binary <- (n_unicos == 2) || is.logical(vetor)
    is_cont   <- (classe %in% c("numeric", "integer")) && (n_unicos > 10) && !is_id
    is_cat    <- (is.factor(vetor) || classe == "character" || (n_unicos <= 10 && !is_binary)) && !is_id
    
    # 3. Diagnóstico Automático do SUJEITO por busca textual no Label
    sujeito <- case_when(
      is_id ~ "meta",
      str_detect(texto_clean, kw_mae)   ~ "m",
      str_detect(texto_clean, kw_rn)    ~ "r",
      str_detect(texto_clean, kw_fam)   ~ "f",
      str_detect(texto_clean, kw_parto) ~ "e",
      TRUE                              ~ "gen" # Genérico / Não classificado
    )
    
    # 4. Extração Automática do CONCEITO (Transforma o Label em snake_case limpo)
    conceito_limpo <- texto_clean %>%
      str_replace_all("[^a-z0-0\\s]", "") %>% # Remove pontuação
      str_split("\\s+") %>%                   # Quebra em palavras
      map_chr(~ .x[!.x %in% c("de", "da", "do", "em", "no", "na", "a", "o", "com", "qual", "quantidade")]) %>% 
      head(3) %>%                             # Pega as 3 primeiras palavras chave do label
      paste(collapse = "_")
    
    # If fallback se o conceito ficar vazio
    if (conceito_limpo == "") conceito_limpo <- nome_col
    
    # 5. Montagem do Nome pela Ontologia
    if (sujeito == "meta") return(paste0("meta_", nome_col))
    
    prefixo_flag <- if (is_binary) "fl_" else ""
    sufixo_tipo  <- case_when(is_cont ~ "_cont", is_cat ~ "_cat", TRUE ~ "")
    
    return(paste0(prefixo_flag, sujeito, "_", conceito_limpo, sufixo_tipo))
  })
  
  # Aplica no banco e garante nomes únicos caso haja duplicatas
  colnames(df) <- make.unique(novos_nomes, sep = "_")
  
  return(df %>% select(order(colnames(.))))
}

autologized_dataset <- autonomo_ontologia_5k(ontologized_dataset)

glimpse(autologized_dataset)

ontologia_ultra_curta <- function(df) {
  
  # 1. DICIONÁRIO DE ABREVIAÇÕES EPIDEMIOLÓGICAS (Adicione quantas quiser aqui)
  abrev_dict <- c(
    "diabetesgestacional|diabetes_gestacional|diabetes" = "diab",
    "hipertensaogestacional|hipertensao_gestacional|hipertensao" = "hip",
    "preeclampsia|pre_eclampsia"                     = "preecl",
    "eclampsia"                                       = "ecl",
    "complicacoesneonatais|complicacoes"              = "compl",
    "obitoneonatalprecoce|obitoneonatal|obito"        = "obito",
    "prenatalconsultassem|prenatal_6_consultas_12sem|prenatal" = "pnat",
    "baixopesoaonascer|baixopeso"                     = "bpn",
    "pesoaonascerkg|pesoaonascer|pesonasc"            = "pesonasc",
    "pregestacaokg|pregestacao|pre_gestacao"          = "pre",
    "posgestacaokg|posgestacao|pos_gestacao"          = "pos",
    "idademaecategorica|idademae|idade"               = "idade",
    "pesomaecategoria|pesomae|peso"                   = "peso",
    "rendamaequintissm|rendamaereais|rendamae|renda"  = "renda",
    "maesolteira|solteira"                            = "solteira",
    "tipoparto|gravidadeparto|parto"                  = "parto",
    "maternidade"                                     = "mat",
    "cidade"                                          = "cid",
    "ano"                                             = "ano"
  )

  colunas <- colnames(df)
  
  novos_nomes <- map2_chr(colunas, df, function(nome_col, vetor) {
    
    texto_limpo <- str_to_lower(nome_col)
    
    # A. Diagnóstico de Sujeito (Expando termos para eliminar o 'gen')
    sujeito <- case_when(
      str_detect(texto_limpo, "^id$|^id_|_id$|ano|cidade|maternidade|centro|estudo") ~ "meta",
      str_detect(texto_limpo, "mae|gestac|prenatal|eclampsia|diab|hip|solteira")     ~ "m",
      str_detect(texto_limpo, "nascer|neonat|rn|obito|bebe|crianca")                 ~ "r",
      str_detect(texto_limpo, "renda|domicil|habit|famili|casa")                     ~ "f",
      str_detect(texto_limpo, "parto")                                               ~ "e",
      TRUE                                                                           ~ "meta"
    )
    
    # B. Aplica o Dicionário de Abreviações
    conceito <- texto_limpo
    for (padrao in names(abrev_dict)) {
      if (str_detect(conceito, padrao)) {
        conceito <- abrev_dict[[padrao]]
        break
      }
    }
    
    # Se não caiu no dicionário, aplica limpeza agressiva de ruídos
    if (conceito == texto_limpo) {
      conceito <- conceito %>%
        str_remove_all("kg$|reais$|sm$|anos$|categorica$|_cat$|_cont$") %>%
        str_remove_all("^mae_|^rn_|^bebe_|^mae|^rn")
    }
    
    # C. Diagnóstico Estatístico do Tipo de Dado
    n_unicos  <- n_distinct(vetor, na.rm = TRUE)
    classe    <- class(vetor)[1]
    is_id     <- str_detect(nome_col, "^id$|^id_|_id$")
    is_binary <- (n_unicos == 2) || is.logical(vetor)
    is_cont   <- (classe %in% c("numeric", "integer")) && (n_unicos > 10) && !is_id
    
    # D. Montagem com Regra de Exclusão Mútua (fl_ OU _cat/_cont, NUNCA os dois)
    if (sujeito == "meta") {
      return(if (is_id) "id_rn" else paste0("meta_", conceito))
    }
    
    if (is_binary) {
      # FLAG: ganha prefixo fl_, mas NÃO ganha sufixo _cat
      return(paste0("fl_", sujeito, "_", conceito))
    } else if (is_cont) {
      # CONTÍNUO
      return(paste0(sujeito, "_", conceito, "_cont"))
    } else {
      # CATEGÓRICO (Não binário)
      return(paste0(sujeito, "_", conceito, "_cat"))
    }
  })
  
  # Garante nomes únicos caso duas variáveis colidam na abreviação
  colnames(df) <- make.unique(novos_nomes, sep = "_")
  
  # Retorna ordenado alfabeticamente
  return(df %>% select(order(colnames(.))))
}

SLZA0022026_ontologized <- ontologia_ultra_curta(autologized_dataset)

SLZA0022026_ontologized |> glimpse()
