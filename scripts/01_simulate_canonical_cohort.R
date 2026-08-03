# =============================================================================
# 01_simulate_canonical_cohort.R
# -----------------------------------------------------------------------------
# Propósito : Simular o banco canônico "verdade" da coorte para a demonstração
#             de governança de dados (RPS-DG). Este é o único ponto de partida
#             para todos os cenários "errado vs. certo" dos scripts seguintes.
# Autor     : Lucas Helal (ORCID: 0000-0002-6900-7185)
# Projeto   : presentation (material didático — dados 100% simulados)
# Criado em : 2026-08-01
# -----------------------------------------------------------------------------
# Log de alterações
#   2026-08-01 | Lucas Helal | Criação do script
#   2026-08-01 | Lucas Helal | Ajuste de sd da idade gestacional; missings
#                              simulados em 2 variáveis; tabela-resumo gt();
#                              integração com 00_dicionario_convencoes.R
# =============================================================================
#
# Este script segue o caminho CERTO desde a origem:
#   - seed fixa (reprodutibilidade)
#   - caminhos relativos via here::here()
#   - valida\u00e7\u00e3o com stopifnot() antes de exportar
#   - hash SHA-256 gerado e registrado em data/audit/
#   - log de gera\u00e7\u00e3o em JSON (quem, quando, com qual script, qual hash)
#
# Os scripts 02+ v\u00e3o pegar ESTE banco como "verdade" e simular o que
# acontece com ele quando processado por vias erradas vs. vias RPS-DG.

pacman::p_load(
  here,       # caminhos relativos
  dplyr,      # manipula\u00e7\u00e3o de dados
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
  tidyverse    # manipula\u00e7\u00e3o de strings

)

set.seed(2026) # reprodutibilidade obrigatória para dados simulados
source(here("scripts", "00_dicionario_convencoes.R")) # funções auxiliares)

# -----------------------------------------------------------------------------
# 1. Parâmetros da simulação
# -----------------------------------------------------------------------------

n_participantes <- 1200

# -----------------------------------------------------------------------------
# 2. Simulação das variáveis de origem (nomes em português, como no
#    instrumento de coleta — convenção do projeto: preservar nome de origem)
# -----------------------------------------------------------------------------

banco_canonico <- tibble(
  id_participante = sprintf("SL2026-%04d", seq_len(n_participantes)),

  sexo_rn = sample(c("Masculino", "Feminino"), n_participantes,
                    replace = TRUE, prob = c(0.512, 0.488)),

  idade_gestacional_semanas = round(
    rnorm(n_participantes, mean = 38.5, sd = 0.5), 1
  ),

  peso_nasc_g = round(
    rnorm(n_participantes, mean = 3150, sd = 480)
  ),

  tipo_parto = sample(c("Vaginal", "Cesárea"), n_participantes,
                       replace = TRUE, prob = c(0.44, 0.56)),

  apgar_1min = pmin(10, pmax(0, round(rnorm(n_participantes, 8.2, 1.1)))),
  apgar_5min = pmin(10, pmax(0, round(rnorm(n_participantes, 9.2, 0.7)))),

  escolaridade_mae_anos = pmin(17, pmax(0, round(
    rnorm(n_participantes, mean = 9.4, sd = 3.6)
  ))),

  idade_mae_anos = pmin(45, pmax(14, round(
    rnorm(n_participantes, mean = 25.8, sd = 6.4)
  ))),

  renda_familiar_t1 = pmax(0, round(
    rlnorm(n_participantes, meanlog = 6.6, sdlog = 0.65)
  )), # em R$, wave 1

  zona_residencia = sample(c("Urbana", "Rural"), n_participantes,
                            replace = TRUE, prob = c(0.86, 0.14)),

  data_nascimento = as.Date("2026-01-01") +
    sample(0:364, n_participantes, replace = TRUE)
)

# -----------------------------------------------------------------------------
# 2.1 Missings simulados (só em algumas variáveis, ~5% cada — realismo:
#     nenhuma coorte real tem 0% de perda em escolaridade/renda na linha
#     de base). Seed própria para este passo, para que o padrão de missing
#     seja reprodutível independentemente da simulação das colunas acima.
# -----------------------------------------------------------------------------

set.seed(123)

banco_canonico <- banco_canonico |>
  mutate(
    escolaridade_mae_anos = ifelse(runif(n_participantes) < 0.05, NA, escolaridade_mae_anos),
    renda_familiar_t1 = ifelse(runif(n_participantes) < 0.05, NA, renda_familiar_t1)
  )

# -----------------------------------------------------------------------------
# 3. Validação antes de exportar (o caminho certo NUNCA exporta sem checar)
# -----------------------------------------------------------------------------

stopifnot(
  "Número de linhas diferente do esperado" =
    nrow(banco_canonico) == n_participantes,
  "IDs duplicados encontrados" =
    !any(duplicated(banco_canonico$id_participante)),
  "peso_nasc_g com valores fisiologicamente impossíveis" =
    all(banco_canonico$peso_nasc_g > 300 & banco_canonico$peso_nasc_g < 6000),
  "idade_gestacional_semanas fora do intervalo plausível" =
    all(banco_canonico$idade_gestacional_semanas >= 22 &
        banco_canonico$idade_gestacional_semanas <= 43),
  "renda_familiar_t1 não pode ser negativa" =
    all(banco_canonico$renda_familiar_t1 >= 0, na.rm = TRUE),
  "Há valores ausentes em variáveis que não deveriam ter NA na linha de base" =
    !anyNA(banco_canonico[c("id_participante", "sexo_rn", "peso_nasc_g")])
)

# -----------------------------------------------------------------------------
# 3.1 Tabela-resumo (contagem de não ausentes e ausentes por variável) —
#     só para checagem visual em aula; não é exportada nem faz parte do log.
# -----------------------------------------------------------------------------

tabela_resumo <- banco_canonico |>
  summarise(across(
    everything(),
    list(count = ~ sum(!is.na(.x)), missing = ~ sum(is.na(.x))),
    .names = "{.col}_{.fn}"
  )) |>
  pivot_longer(
    cols = everything(),
    names_to = c("variavel", "tipo"),
    names_pattern = "^(.*)_(count|missing)$",
    values_to = "valor"
  ) |>
  pivot_wider(names_from = tipo, values_from = valor) |>
  select(variavel, count, missing) |>
  arrange(desc(missing))

tabela_resumo_gt <- tabela_resumo |>
  gt() |>
  tab_header(
    title = md("**Resumo do Banco Canônico Simulado**"),
    subtitle = md("Contagem de valores presentes e ausentes por variável")
  ) |>
  cols_label(
    variavel = "Variável",
    count = "N não ausente",
    missing = "N ausente"
  ) |>
  fmt_number(columns = c(count, missing), decimals = 0) |>
  tab_options(
    table.font.size = px(14),
    heading.title.font.size = px(16),
    heading.subtitle.font.size = px(14)
  )

print(tabela_resumo_gt) # visível ao rodar interativamente no RStudio

# -----------------------------------------------------------------------------
# 4. Exportação + nome padronizado + hash SHA-256 + log de auditoria
#    (esta é a prática que os cenários "errado" dos próximos scripts NÃO farão)
# -----------------------------------------------------------------------------

dir.create(here("data", "canonical"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("data", "audit"), recursive = TRUE, showWarnings = FALSE)

gerar_nome_arquivo <- function(coorte, etapa, componente_rpsdg,
                                 sensibilidade, versao, extensao) {
  data_atual <- format(Sys.Date(), "%Y%m%d")
  nome <- paste(coorte, etapa, componente_rpsdg, sensibilidade,
                paste0("v", versao), data_atual, sep = "_")
  paste0(nome, ".", extensao)
}

nome_arquivo <- gerar_nome_arquivo(
  coorte = "A", etapa = "INC", componente_rpsdg = "MERGE",
  sensibilidade = "P2", versao = 1, extensao = "csv"
)
# -> "A_INC_MERGE_P2_v1_20260801.csv"

caminho_canonico <- here("data", "canonical", nome_arquivo)

write_csv(banco_canonico, caminho_canonico)

# gera hash SHA-256 do arquivo exportado e incorpora no registro


registro <- montar_log_entry(
  caminho_arquivo = caminho_canonico,
  coorte = "A", etapa = "INC", componente_rpsdg = "MERGE",
  sensibilidade = "P2", destinatario_funcao = "COORD",
  script_gerador = "01_simulate_canonical_cohort.R",
  gerado_por_orcid = "0000-0002-6900-7185",
  seed = 2026
)

# -----------------------------------------------------------------------------
# 5. Confirmação no console (útil em aula, ao vivo)
# -----------------------------------------------------------------------------

message("Banco canônico simulado criado com sucesso.")
message("Arquivo: ", nome_arquivo)
message("Linhas: ", nrow(banco_canonico), " | Colunas: ", ncol(banco_canonico))
message("SHA-256: ", registro$sha256)
message("Log de auditoria: ", here("data", "audit", "log_auditoria.jsonl"))   
message("Bloco: ", registro)

glimpse()