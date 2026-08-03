# =============================================================================
# 02a_incoming_wrong_multiple_channels.R
# -----------------------------------------------------------------------------
# Propósito : Demonstrar o PROBLEMA 1 — distribuição de dados por vias
#             frágeis. Simula 4 entrevistadores de campo enviando o mesmo
#             tipo de lote (onda de seguimento aos 6 meses) para o
#             processamento, cada um por um canal informal diferente.
#             Cada canal introduz o tipo de dano que causa na vida real.
# Autor     : Lucas Helal (ORCID: 0000-0002-6900-7185)
# Projeto   : presentation (material didático — dados 100% simulados)
# Criado em : 2026-08-01
# -----------------------------------------------------------------------------
# Log de alterações
#   2026-08-01 | Lucas Helal | Criação do script
# =============================================================================
#
# ATENÇÃO: este script reproduz DE PROPÓSITO o caminho ERRADO.
# Não há hash, não há log de auditoria, não há protocolo de nomeação —
# porque é exatamente isso que falta na prática hoje. O contraponto
# (caminho certo, protocolo SEAL) fica no script 02b.
#
# Pipeline representado: entrevistadores -> centro de coleta -> processamento
# Este script cobre o primeiro trecho: entrevistadores -> processamento,
# pulando o controle que o centro de coleta deveria fazer.

pacman::p_load(here, dplyr, tibble, stringr, purrr, readr, writexl)

source(here("scripts", "00_dicionario_convencoes.R"))

set.seed(2026)

# banco de referência: o BANCO BRUTO gerado por 01_simulate_raw_cohort.R —
# este script só usa dele os IDs de participante, para simular uma nova
# onda de coleta; não pressupõe que o bruto já esteja processado/canônico.
banco_bruto <- read_csv(
  here("data", "canonical", "A_INC_MERGE_P2_v1_20260801.csv"),
  show_col_types = FALSE
)

# -----------------------------------------------------------------------------
# 1. "Verdade" da onda de seguimento aos 6 meses (uso interno deste script
#    apenas — na vida real, isso NUNCA é salvo em lugar nenhum antes de
#    passar pelos entrevistadores; é só o gabarito para simularmos o dano)
# -----------------------------------------------------------------------------

amostra_6m <- banco_bruto |>
  slice_sample(n = 400) |>
  select(id_participante) |>
  mutate(
    peso_6m_g = round(rnorm(n(), mean = 7600, sd = 850)),
    comprimento_6m_cm = round(rnorm(n(), mean = 66.5, sd = 2.6), 1),
    aleitamento_materno_exclusivo = sample(
      c("Sim", "Não"), n(), replace = TRUE, prob = c(0.42, 0.58)
    ),
    data_entrevista = as.Date("2026-07-01") + sample(0:30, n(), replace = TRUE)
  )

dividir_em_lotes <- function(df, n_lotes) {
  idx <- sample(rep(seq_len(n_lotes), length.out = nrow(df)))
  split(df, idx)
}

lotes <- dividir_em_lotes(amostra_6m, 4)

# -----------------------------------------------------------------------------
# 2. Entrevistador 1 — canal: e-mail pessoal
#    Dano típico: problema de codificação de caracteres ao reabrir o CSV
#    em outro computador/editor (acentos corrompidos), e planilha local do
#    Excel troca ponto por vírgula decimal sem avisar.
# -----------------------------------------------------------------------------

lote_1_email <- lotes[[1]] |>
  mutate(
    aleitamento_materno_exclusivo = case_when(
      aleitamento_materno_exclusivo == "Não" ~ "N?o", # acento corrompido
      TRUE ~ aleitamento_materno_exclusivo
    ),
    comprimento_6m_cm = str_replace(as.character(comprimento_6m_cm), "\\.", ",")
    # vira texto com vírgula decimal -> vai quebrar leitura numérica depois
  )

lote_1_email

write_csv(
  lote_1_email,
  here("data", "audit", "dados entrevistador1 (enviado por email).csv")
)

# -----------------------------------------------------------------------------
# 3. Entrevistador 2 — canal: pendrive
#    Dano típico: entrega uma versão desatualizada, porque esqueceu de
#    copiar de novo depois da última edição. Faltam os últimos registros.
# -----------------------------------------------------------------------------

lote_2_pendrive_completo <- lotes[[2]]
lote_2_pendrive_desatualizado <- lote_2_pendrive_completo |>
  slice_head(prop = 0.85) # ~15% dos registros ficaram "para trás" no pendrive

lote_2_pendrive_completo
lote_2_pendrive_desatualizado

write_csv(
  lote_2_pendrive_desatualizado,
  here("data", "audit", "dados_final_FINAL_v2_pendrive.csv")
)

# -----------------------------------------------------------------------------
# 4. Entrevistador 3 — canal: WhatsApp (foto da planilha, retranscrita
#    manualmente por quem recebeu)
#    Dano típico: erros de digitação no ID, linhas duplicadas, uma coluna
#    esquecida na retranscrição.
# -----------------------------------------------------------------------------

trocar_dois_digitos <- function(id) {
  # simula erro de digitação: troca os dois últimos dígitos de posição
  prefixo <- str_sub(id, 1, -3)
  dois_ultimos <- str_sub(id, -2, -1)
  paste0(prefixo, str_sub(dois_ultimos, 2, 2), str_sub(dois_ultimos, 1, 1))
}

idx_com_erro_digitacao <- sample(seq_len(nrow(lotes[[3]])), size = 6)

lote_3_whatsapp <- lotes[[3]]
lote_3_whatsapp$id_participante[idx_com_erro_digitacao] <- purrr::map_chr(
  lote_3_whatsapp$id_participante[idx_com_erro_digitacao],
  trocar_dois_digitos
)

lote_3_whatsapp

# duplica 3 linhas por retranscrição (quem passou a limpo colou duas vezes)
linhas_duplicadas <- lote_3_whatsapp |> slice_sample(n = 3)
lote_3_whatsapp <- bind_rows(lote_3_whatsapp, linhas_duplicadas) |>
  select(-comprimento_6m_cm) # coluna esquecida na retranscrição

write_csv(
  lote_3_whatsapp,
  here("data", "audit", "planilha_whatsapp_entrevistador3.csv")
)

# -----------------------------------------------------------------------------
# 5. Entrevistador 4 — canal: planilha via link aberto (Google Sheets
#    editado por mais de uma pessoa ao mesmo tempo)
#    Dano típico: cabeçalho duplicado no meio do arquivo (alguém colou os
#    dados de novo por engano) e ordem de colunas diferente do padrão.
# -----------------------------------------------------------------------------

lote_4_planilha <- lotes[[4]] |>
  select(id_participante, data_entrevista, peso_6m_g,
         aleitamento_materno_exclusivo, comprimento_6m_cm) # ordem trocada

lote_4_planilha

cabecalho_duplicado <- tibble(
  id_participante = "id_participante",
  data_entrevista = "data_entrevista",
  peso_6m_g = "peso_6m_g",
  aleitamento_materno_exclusivo = "aleitamento_materno_exclusivo",
  comprimento_6m_cm = "comprimento_6m_cm"
)

lote_4_planilha_corrompida <- bind_rows(
  slice_head(lote_4_planilha, n = 40),
  cabecalho_duplicado, # linha de cabeçalho colada no meio do arquivo
  slice_tail(lote_4_planilha, n = nrow(lote_4_planilha) - 40)
)

write_xlsx(
  cabecalho_duplicado,
  here("data", "audit", "COPIA planilha compartilhada - entrevistador 4.xlsx")
)

# -----------------------------------------------------------------------------
# 6. O que NÃO existe neste cenário (de propósito):
#    - nenhum arquivo de manifesto listando o que deveria ter chegado
#    - nenhum hash gerado ou conferido
#    - nenhum registro de quem enviou o quê e quando
#    - nomes de arquivo sem convenção (cada um do seu jeito)
#    Isso é o que o script 03 (processamento) vai ter que "adivinhar" a
#    partir da bagunça em data/incoming/.
# -----------------------------------------------------------------------------

message("4 lotes 'recebidos' em data/incoming/, cada um com um tipo de dano diferente:")
message(" 1) e-mail pessoal        -> acento corrompido + decimal como texto")
message(" 2) pendrive desatualizado -> ~15% dos registros faltando")
message(" 3) WhatsApp/retranscrição -> IDs com erro de digitação, linhas duplicadas, coluna perdida")
message(" 4) planilha compartilhada -> cabeçalho duplicado no meio do arquivo, ordem de colunas trocada")
message("Nenhum hash, manifesto ou log foi gerado -- de propósito.")
