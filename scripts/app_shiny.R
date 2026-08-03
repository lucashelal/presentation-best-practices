library(pacman)
p_load(dplyr, gt, here)

# ------------------------------------------------------------------
# Dicionário de governança documental
# numeracao = ordem sequencial da etapa dentro do fluxo do processo
# (usada como sufixo de nomenclatura: PREFIXO1_PREFIXO2_PREFIXO3_NN)
# ------------------------------------------------------------------

governanca <- tibble::tribble(
  ~etapa, ~subetapa, ~documento, ~responsavel,
  ~prefixo_1, ~prefixo_2, ~prefixo_3, ~numeracao,
  ~confidencialidade, ~checksum, ~guarda_checksum,
  
  "Construção de instrumentos", "Consolidação de instrumento",
  "Formulário de consolidação por domínio", "Responsável pelo domínio",
  "QUEST", "INC", NA, "01",
  "confidencial", "SIM", "pasta própria",
  
  "Construção de instrumentos", "Consolidação total de instrumentos",
  "Formulário com codificação de variáveis", "Coordenação do projeto",
  "QUEST", "COD", NA, "02",
  "confidencial", "SIM", "pasta própria",
  
  "Construção de instrumentos", "Consolidação final dos instrumentos",
  "Inquérito completo pronto", "Coordenação do projeto e revisores",
  "QUEST", "TOTAL", NA, "03",
  "confidencial", "SIM", "pasta própria",
  
  "Construção codebook padronizado", "Codebook padronizado interno",
  "Formulário de consolidação do codebook + cópia do codebook final versionado",
  "Coordenação do projeto e revisores",
  "CODEBOOK", "MAIN", NA, "04",
  "secreto", "SIM", "pasta própria",
  
  "Espelho REDCap", "Inserção de variáveis no REDCap",
  "Formulário de inserção com cópia do espelho e codificação de variáveis",
  "Analista responsável",
  "ENTR", "INSERC", NA, "05",
  "secreto", "SIM", "pasta própria",
  
  "Validação coleta de dados REDCap", "Controle de qualidade por amostragem",
  "Formulário de auditoria com relatório em Rmd", "Analista responsável",
  "ENTR", "VALID", NA, "06",
  "secreto", "SIM", "pasta própria",
  
  "Dados brutos", "Tratamento prévio dados brutos",
  "Formulário de tratamento com relatório em Rmd e scripts", "Analista responsável",
  "DATA", "RAW", "PROCESS", "07",
  "secreto", "SIM", "pasta própria",
  
  "Dados brutos", "Depósito dados brutos",
  "Formulário de depósito dos dados brutos para analista", "Analista responsável",
  "DATA", "RAW", "DEPOSIT", "08",
  "secreto", "SIM", "pasta própria",
  
  "Dados brutos", "Tratamento dados brutos para incorporação dataset canônico",
  "Formulário de tratamento com relatório em Rmd e scripts", "Analista responsável",
  "DATA", "RAW", "INC", "09",
  "secreto", "SIM", "pasta própria",
  
  "Dados brutos", "Depósito dados brutos e processados para incorporação",
  "Formulário de finalização com relatório em Rmd e scripts", "Analista responsável",
  "DATA", "PROCESSED", "INC", "10",
  "confidencial", "SIM", "pasta própria",
  
  "Dados processados", "Incorporação dos dados processados no banco canônico",
  "Formulário de inserção com cópia do espelho e codificação de variáveis",
  "Analista responsável e coordenação",
  "DATA", "PROCESSED", "BANCO", "11",
  "secreto", "SIM", "pasta própria",
  
  "Banco canônico", "Checksum do banco canônico atualizado com dados novos",
  "Formulário de inserção com scripts de checksum e relatório",
  "Analistas responsáveis e coordenação",
  "DATA", "CANONICAL", "INS", "12",
  "secreto", "SIM", "pasta própria",
  
  "Banco canônico", "Versionamento de banco canônico para banco de distribuição",
  "Formulário de modificação com scripts, checksum e relatório",
  "Analistas responsáveis e coordenação",
  "DATA", "CANONICAL", "VERSION", "13",
  "confidencial", "SIM", "pasta própria",
  
  "Distribuição de dados", "Recebimento de solicitação de variáveis por terceiros",
  "Formulário de recebimento", "Analistas responsáveis e coordenação",
  "DATA", "PUBLIC", "SPLIT", "14",
  "confidencial", "SIM", "pasta própria",
  
  "Codebook público", "Geração de codebook público",
  "Formulário de geração de codebook público, espelho do codebook interno com omissão de variáveis sensíveis",
  "Analistas responsáveis e coordenação",
  "DATA", "PUBLIC", "CODEBOOK", "15",
  "público", "SIM", "pasta própria",
  
  "Distribuição de dados", "Recebimento de solicitação de variáveis sensíveis por terceiros",
  "Formulário de geração do dataset a ser distribuído com assinatura da coordenação",
  "Analistas responsáveis e coordenação",
  "DATA", "PUBLIC", "SENS", "16",
  "ultraconfidencial", "SIM", "pasta própria"
)

# ------------------------------------------------------------------
# Código de documento pronto (para nomear os arquivos de fato)
# ------------------------------------------------------------------
governanca <- governanca |>
  mutate(
    codigo_documento = paste(
      prefixo_1,
      prefixo_2,
      ifelse(is.na(prefixo_3), NA, prefixo_3),
      numeracao,
      sep = "_"
    ) |> gsub("_NA", "", x = _)
  )

# saveRDS(governanca, here("governanca_documental.rds"))
readr::write_csv(governanca, here("governanca_documental.csv"))

# ------------------------------------------------------------------
# Tabela gt para uso na apresentação Quarto (revealjs)
# No .qmd, basta: source(here("tabela_governanca_documental.R"))
# e depois chamar `tabela_governanca` num chunk
# ------------------------------------------------------------------

tabela_governanca <- governanca |>
  select(etapa, subetapa, codigo_documento, responsavel, confidencialidade) |>
  gt(groupname_col = "etapa") |>
  tab_header(
    title = "Governança Documental — Fluxo do Projeto",
    subtitle = "Da construção de instrumentos à distribuição de dados"
  ) |>
  cols_label(
    subetapa = "Subetapa",
    codigo_documento = "Código do documento",
    responsavel = "Responsável",
    confidencialidade = "Confidencialidade"
  ) |>
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_row_groups()
  ) |>
  tab_style(
    style = list(cell_fill(color = "#5c2626"), cell_text(color = "white")),
    locations = cells_body(
      columns = confidencialidade,
      rows = confidencialidade %in% c("secreto", "ultraconfidencial")
    )
  ) |>
  tab_style(
    style = list(cell_fill(color = "#2f5c2f"), cell_text(color = "white")),
    locations = cells_body(
      columns = confidencialidade,
      rows = confidencialidade == "público"
    )
  ) |>
  tab_style(
    style = list(cell_fill(color = "#5c4a26"), cell_text(color = "white")),
    locations = cells_body(
      columns = confidencialidade,
      rows = confidencialidade == "confidencial"
    )
  ) |>
  opt_table_font(font = "Helvetica") |>
  tab_options(
    table.font.size = px(13),
    heading.title.font.size = px(20),
    row_group.font.weight = "bold",
    table.background.color = "#1a1a1a",
    table.font.color = "white",
    column_labels.background.color = "#2b2b2b",
    row_group.background.color = "#2b2b2b",
    table_body.hlines.color = "#444444",
    table.border.top.color = "#444444",
    table.border.bottom.color = "#444444"
  )

tabela_governanca
