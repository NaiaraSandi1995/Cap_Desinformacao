# =====================================================================
# ANÁLISE DE CONTEÚDO — DESINFORMAÇÃO AMBIENTAL NA AMAZÔNIA
# Corpus: 261 checagens (Agência Lupa, Projeto Comprova, Aos Fatos)
# Base: DADOS_GERAIS.xlsx, aba "base"
#
# Estrutura do arquivo (BASEFINAL.xlsx / aba "BASER"):
#   linha 1 = nomes das variáveis
#   linha 2 em diante = dados (261 checagens)
#
# Lógica: cada bloco de análise responde a uma dimensão da questão de
# pesquisa — o QUE se disputa, QUANDO, por QUEM, com que INCLINAÇÃO e
# por meio de quais NARRATIVAS.
# =====================================================================

# ---------------------------------------------------------------------
# 0. PACOTES E LEITURA
# ---------------------------------------------------------------------
library(tidyverse)
library(readxl)
library(janitor)



library(readxl)
BASEFINAL <- read_excel("BASEFINAL.xlsx")
View(BASEFINAL)

dados <- BASEFINAL


# Conferência imediata: precisa dar 261.
stopifnot(nrow(dados) == 261)
N <- nrow(dados)
message("Corpus lido: ", N, " checagens.")

# ---------------------------------------------------------------------
# 1. RÓTULOS DO LIVRO DE CÓDIGOS
#    (transforma códigos numéricos em fatores legíveis)
# ---------------------------------------------------------------------

rot_veracidade <- c(`1` = "Falso",
                    `2` = "Verdadeiro, mas",
                    `3` = "Outro")

rot_tema <- c(`1` = "Queimadas e incêndios",
              `2` = "Desmatamento",
              `3` = "Mudanças climáticas / clima",
              `4` = "COP30 e governança climática internacional",
              `5` = "Petróleo e Foz do Amazonas",
              `6` = "Infraestrutura — BR-319",
              `7` = "Infraestrutura — Ferrogrão",
              `8` = "Garimpo e mineração",
              `9` = "Povos indígenas e territórios tradicionais",
              `10` = "Biodiversidade, fauna e flora",
              `11` = "Outro")

rot_ator_central <- c(`1` = "Governo federal / Presidência",
                      `2` = "Governos estaduais/municipais",
                      `3` = "Órgãos ambientais",
                      `4` = "Judiciário / STF",
                      `5` = "Congresso / parlamentares",
                      `6` = "ONGs e ambientalistas",
                      `7` = "Organismos internacionais",
                      `8` = "Governos/autoridades estrangeiras",
                      `9` = "Celebridades e influenciadores",
                      `10` = "Empresas e setor produtivo",
                      `11` = "Povos indígenas e lideranças",
                      `12` = "Cientistas, universidades e imprensa")

rot_valencia <- c(`1` = "Contrária à proteção ambiental",
                  `2` = "Favorável à proteção ambiental",
                  `3` = "Ambígua / não se aplica")

rot_formato <- c(`1` = "Texto", `2` = "Vídeo", `3` = "Outro")

rot_tecnica <- c(`1` = "Conteúdo fabricado",
                 `2` = "Conteúdo manipulado",
                 `3` = "Contexto falso / descontextualização",
                 `4` = "Falsa conexão",
                 `5` = "Conteúdo enganoso",
                 `6` = "Conteúdo impostor",
                 `7` = "Sátira interpretada como real")

# Converte com segurança (valores inválidos viram NA) e aplica rótulos.
rotular <- function(x, tabela) {
  x <- suppressWarnings(as.integer(x))
  factor(tabela[as.character(x)], levels = unname(tabela))
}

dados <- dados |>
  mutate(
    agencia      = factor(agencia, levels = c("Lupa", "Comprova", "Aos Fatos")),
    ano          = as.integer(ano),
    veracidade   = rotular(classificacao_nossaN, rot_veracidade),
    tema         = rotular(tema_principal, rot_tema),
    # valores 0 indefinidos (id 75) tratados como não codificados -> NA
    ator_central_lab = rotular(na_if(as.integer(ator_central), 0), rot_ator_central),
    valencia     = rotular(na_if(as.integer(direcionamento_pauta), 0), rot_valencia),
    formato_lab  = rotular(formato, rot_formato),
    # técnica: NA legítimo = discurso político (não aplicável); 0 = erro -> NA
    tecnica_lab  = rotular(na_if(as.integer(tecnica_desinformacao), 0), rot_tecnica),
    discurso_politico = is.na(suppressWarnings(as.integer(tecnica_desinformacao))) |
                        as.integer(tecnica_desinformacao) == 0
  )

# ---------------------------------------------------------------------
# 2. FUNÇÕES AUXILIARES
# ---------------------------------------------------------------------

# Tabela de MÚLTIPLAS MENÇÕES (baterias dicotômicas 0/1).
# O % é calculado sobre N -> a soma ultrapassa 100% (co-ocorrência).
tabela_multipla <- function(df, vars, rotulos, base = N) {
  df |>
    summarise(across(all_of(vars), ~ sum(.x == 1, na.rm = TRUE))) |>
    pivot_longer(everything(), names_to = "variavel", values_to = "n") |>
    mutate(categoria = rotulos[variavel],
           pct = round(100 * n / base, 1)) |>
    arrange(desc(n)) |>
    select(categoria, n, pct)
}

# Tabela de categoria única com n e % (sobre respostas válidas).
tabela_simples <- function(df, var) {
  df |>
    filter(!is.na({{ var }})) |>
    count({{ var }}) |>
    mutate(pct = round(100 * n / sum(n), 1)) |>
    arrange(desc(n))
}

# Cruzamento com % por LINHA (útil p/ "dentro de cada X, como se distribui Y").
crosstab_pct <- function(df, linha, coluna) {
  df |>
    filter(!is.na({{ linha }}), !is.na({{ coluna }})) |>
    count({{ linha }}, {{ coluna }}) |>
    group_by({{ linha }}) |>
    mutate(pct_linha = round(100 * n / sum(n), 1)) |>
    ungroup()
}

# Vetores de rótulos para as baterias dicotômicas:
rot_atores <- c(
  ator_governo_federal = "Governo federal / Presidência",
  ator_governos_estaduais_municipais = "Governos estaduais/municipais",
  ator_orgaos_ambientais = "Órgãos ambientais (IBAMA, INPE...)",
  ator_judiciario_stf = "Judiciário / STF",
  ator_congresso_parlamentares = "Congresso / parlamentares",
  ator_ongs_ambientalistas = "ONGs e ambientalistas",
  ator_organismos_internacionais = "Organismos internacionais",
  ator_governos_estrangeiros = "Governos/autoridades estrangeiras",
  ator_celebridades_influenciadores = "Celebridades e influenciadores",
  ator_empresas_setor_produtivo = "Empresas e setor produtivo",
  ator_povos_indigenas_liderancas = "Povos indígenas e lideranças",
  ator_cientistas_universidades_imprensa = "Cientistas, universidades e imprensa"
)

rot_plataformas <- c(
  plataforma_facebook = "Facebook",
  plataforma_x_twitter = "X / Twitter",
  plataforma_whatsapp = "WhatsApp",
  plataforma_instagram = "Instagram",
  plataforma_tiktok = "TikTok",
  plataforma_youtube = "YouTube",
  plataforma_telegram = "Telegram",
  plataforma_kwai = "Kwai",
  plataforma_sites_blogs = "Sites / blogs",
  plataforma_nao_identificada = "Não identificada"
)

rot_gestoes <- c(
  gestao_dilma = "Dilma (até 2016)",
  gestao_temer = "Temer (2016–2018)",
  gestao_bolsonaro = "Bolsonaro (2019–2022)",
  gestao_lula_iii = "Lula III (2023–)"
)

rot_narrativas <- c(
  narrativa_negacionismo_cientifico = "Negacionismo científico-climático",
  narrativa_teorias_conspiratorias = "Teorias conspiratórias",
  narrativa_deslegitimacao_instituicoes = "Deslegitimação de instituições",
  narrativa_grandes_projetos_infraestrutura = "Disputa sobre grandes projetos",
  narrativa_conflitos_povos_indigenas = "Conflitos sobre povos indígenas",
  narrativa_soberania_internacionalizacao = "Soberania / internacionalização",
  narrativa_atribuicao_responsabilidade = "Atribuição/desvio de responsabilidade",
  narrativa_minimizacao_exaltacao = "Minimização ou exaltação",
  narrativa_outra = "Outra narrativa"
)

vars_atores      <- names(rot_atores)
vars_plataformas <- names(rot_plataformas)
vars_gestoes     <- names(rot_gestoes)
vars_narrativas  <- names(rot_narrativas)

# =====================================================================
# BLOCO A — CARACTERIZAÇÃO DO CONTEÚDO VERIFICADO
# =====================================================================

# Veracidade (Tabela de etiquetas padronizadas)
tab_veracidade <- tabela_simples(dados, veracidade)
print(tab_veracidade)

# Distribuição por agência
tab_agencia <- tabela_simples(dados, agencia)
print(tab_agencia)

# =====================================================================
# BLOCO B — TEMAS EM DISPUTA
# =====================================================================

# Tema principal (geral)
tab_tema <- tabela_simples(dados, tema)
print(tab_tema)

# Tema principal por agência (sua Tabela 3): % sobre o total geral
tab_tema_agencia <- dados |>
  filter(!is.na(tema)) |>
  count(tema, agencia) |>
  mutate(pct = round(100 * n / N, 1)) |>
  select(-n) |>
  pivot_wider(names_from = agencia, values_from = pct, values_fill = 0) |>
  rowwise() |>
  mutate(`Total Geral` = sum(c_across(where(is.numeric)))) |>
  ungroup() |>
  arrange(desc(`Total Geral`))
print(tab_tema_agencia)

# Tema x ano (base do Gráfico 1). Para o gráfico, agrupamos os temas
# menos frequentes em "Outros" para não poluir a visualização.
top_temas <- tab_tema |> slice_head(n = 5) |> pull(tema) |> as.character()

dados_graf <- dados |>
  filter(!is.na(tema)) |>
  mutate(tema_graf = if_else(as.character(tema) %in% top_temas,
                             as.character(tema), "Outros temas")) |>
  count(ano, tema_graf)

grafico_tema_ano <- ggplot(dados_graf, aes(ano, n, fill = tema_graf)) +
  geom_area(alpha = .85, color = "white", linewidth = .2) +
  scale_x_continuous(breaks = seq(min(dados$ano), max(dados$ano), 1)) +
  labs(title = "Temáticas da desinformação ambiental por ano",
       x = NULL, y = "Nº de checagens", fill = "Tema") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")
print(grafico_tema_ano)

# ggsave("grafico1_tema_ano.png", grafico_tema_ano, width = 9, height = 5, dpi = 300)

# =====================================================================
# BLOCO D — CIRCULAÇÃO (plataformas, formato, técnica)
# =====================================================================

# Plataformas (múltiplas menções -> soma > 100%)
tab_plataformas <- tabela_multipla(dados, vars_plataformas, rot_plataformas)
print(tab_plataformas)

# Formato
tab_formato <- tabela_simples(dados, formato_lab)
print(tab_formato)

# Técnica de desinformação — calculada sobre a base APLICÁVEL
# (exclui os casos de discurso político, onde a tipologia não se aplica).
base_tecnica <- dados |> filter(!discurso_politico)
tab_tecnica <- tabela_simples(base_tecnica, tecnica_lab)
print(tab_tecnica)

# Quanto do corpus é discurso político (técnica não aplicável):
dados |> count(discurso_politico) |>
  mutate(pct = round(100 * n / N, 1)) |> print()

# =====================================================================
# BLOCO C — DIMENSÃO POLÍTICA (o núcleo da questão de pesquisa)
# =====================================================================

# Atores mobilizados (múltiplas menções)
tab_atores <- tabela_multipla(dados, vars_atores, rot_atores)
print(tab_atores)

# Ator central (categoria única)
tab_ator_central <- tabela_simples(dados, ator_central_lab)
print(tab_ator_central)

# Valência: a desinformação joga a favor ou contra a proteção ambiental?
tab_valencia <- tabela_simples(dados, valencia)
print(tab_valencia)

# Gestões governamentais acionadas (múltiplas menções)
tab_gestoes <- tabela_multipla(dados, vars_gestoes, rot_gestoes)
print(tab_gestoes)

# --- Cruzamentos que revelam o USO político da desinformação ---

# (a) Valência dentro de cada gestão: qual governo é atacado / defendido
val_por_gestao <- map_dfr(vars_gestoes, function(v) {
  dados |>
    filter(.data[[v]] == 1, !is.na(valencia)) |>
    count(valencia) |>
    mutate(gestao = rot_gestoes[v],
           pct = round(100 * n / sum(n), 1))
})
print(val_por_gestao)

# (b) Ator central x valência
ct_ator_valencia <- crosstab_pct(dados, ator_central_lab, valencia)
print(ct_ator_valencia)

# (c) Tema x valência
ct_tema_valencia <- crosstab_pct(dados, tema, valencia)
print(ct_tema_valencia)

# =====================================================================
# BLOCO E — NARRATIVAS (núcleo interpretativo)
# =====================================================================

# Frequência das narrativas (múltiplas menções)
tab_narrativas <- tabela_multipla(dados, vars_narrativas, rot_narrativas)
print(tab_narrativas)

# Matriz de CO-OCORRÊNCIA: quais narrativas aparecem juntas.
# Diagonal = total de cada narrativa; fora da diagonal = pares.
mat_narr <- dados |>
  select(all_of(vars_narrativas)) |>
  mutate(across(everything(), ~ replace_na(as.integer(.x), 0L))) |>
  as.matrix()
coocorrencia <- crossprod(mat_narr)
dimnames(coocorrencia) <- list(rot_narrativas, rot_narrativas)
print(coocorrencia)

# Narrativa x tema: qual narrativa domina cada tema (múltiplas menções)
narr_por_tema <- map_dfr(vars_narrativas, function(v) {
  dados |>
    filter(.data[[v]] == 1, !is.na(tema)) |>
    count(tema) |>
    mutate(narrativa = rot_narrativas[v])
}) |>
  pivot_wider(names_from = narrativa, values_from = n, values_fill = 0)
print(narr_por_tema)

# Narrativa x ano: evolução temporal de cada narrativa
narr_por_ano <- map_dfr(vars_narrativas, function(v) {
  dados |>
    filter(.data[[v]] == 1) |>
    count(ano) |>
    mutate(narrativa = rot_narrativas[v])
})
print(narr_por_ano)

# =====================================================================
# SÍNTESE PARA A QUESTÃO DE PESQUISA
# Recorte 2023–2026 (Lula III) vs período anterior, se quiser comparar
# como a desinformação se reorganiza politicamente entre gestões.
# =====================================================================

sintese_periodo <- dados |>
  mutate(periodo = if_else(ano >= 2023, "2023–2026", "Até 2022")) |>
  filter(!is.na(valencia)) |>
  count(periodo, valencia) |>
  group_by(periodo) |>
  mutate(pct = round(100 * n / sum(n), 1)) |>
  ungroup()
print(sintese_periodo)

# =====================================================================
# CAMPOS ABERTOS — para leitura qualitativa (feita por você)
# Exporta os conflitos políticos descritos, junto de tema, ator e valência,
# para agrupamento manual das disputas centrais.
# =====================================================================

campos_qualitativos <- dados |>
  select(id_checagem, ano, agencia, tema, ator_central_lab,
         valencia, conflito_politico, narrativa_outra_especificar) |>
  filter(!is.na(conflito_politico) & conflito_politico != "")

# write_csv(campos_qualitativos, "conflitos_para_leitura.csv")
print(head(campos_qualitativos, 10))

# =====================================================================
# FIM
# =====================================================================

# #####################################################################
# #####################################################################
# PARTE 2 — SAÍDAS PARA O ARTIGO
# Tabelas formatadas (exportáveis p/ Word), gráficos em pastel e
# análises adicionais de análise de conteúdo.
# Requer que a PARTE 1 acima tenha sido executada (usa seus objetos).
# #####################################################################
# #####################################################################

# Pacotes adicionais (rode uma vez):
# install.packages(c("flextable","officer","scales","ggrepel",
#                    "FactoMineR","factoextra"))


library(flextable)
library(officer)
library(scales)

# ---------------------------------------------------------------------
# 8. ESTILO COMUM (paleta pastel + tema dos gráficos + helper de tabela)
# ---------------------------------------------------------------------

# Paleta pastel com categorias suficientes p/ os 11 temas.
pal_pastel <- c("#A8D5BA", "#F6C6AD", "#F7E1A0", "#B8D0EB", "#E7B7D8",
                "#C9C9E3", "#D5E1A3", "#F5B7B1", "#AED6D6", "#D2B4DE",
                "#F0E4C1")
pastel_unico <- "#A8C6DE"   # cor única para barras de frequência simples

tema_artigo <- function(base = 12) {
  theme_minimal(base_size = base) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          plot.title = element_text(face = "bold", size = base + 1),
          plot.caption = element_text(color = "grey40", hjust = 0),
          legend.position = "bottom",
          axis.title = element_text(color = "grey30"))
}

# Acrescenta "%" a um vetor numérico (para exibição em tabela).
pct_chr <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")

# Constrói uma flextable em padrão de artigo (Times, régua superior/inferior,
# legenda e fonte). Cole a saída no Word ou exporte no bloco 11.
tabela_artigo <- function(df, titulo = NULL,
                          fonte = "Fonte: elaboração própria (2026).") {
  ft <- flextable(df) |>
    theme_booktabs() |>
    font(fontname = "Times New Roman", part = "all") |>
    fontsize(size = 10, part = "all") |>
    align(align = "center", part = "all") |>
    align(j = 1, align = "left", part = "all") |>
    bold(part = "header") |>
    autofit()
  if (!is.null(titulo)) ft <- set_caption(ft, titulo)
  ft <- ft |>
    add_footer_lines(fonte) |>
    fontsize(size = 8, part = "footer") |>
    italic(part = "footer")
  ft
}

# ---------------------------------------------------------------------
# 9. TABELAS FORMATADAS PARA O ARTIGO
#    (versões de exibição a partir dos objetos da PARTE 1)
# ---------------------------------------------------------------------

# Tabela — Veracidade
disp_veracidade <- tab_veracidade |>
  transmute(`Classificação` = veracidade, n, `%` = pct_chr(pct))
ft_veracidade <- tabela_artigo(disp_veracidade,
                               "Tabela — Classificação de veracidade das checagens (n = 261)")

# Tabela — Tema principal (geral)
disp_tema <- tab_tema |>
  transmute(`Tema principal` = tema, n, `%` = pct_chr(pct))
ft_tema <- tabela_artigo(disp_tema,
                         "Tabela — Distribuição das checagens por tema principal")

# Tabela — Tema x agência (a sua Tabela 3)
disp_tema_agencia <- tab_tema_agencia |>
  mutate(across(where(is.numeric), pct_chr)) |>
  rename(`Tema principal` = tema)
ft_tema_agencia <- tabela_artigo(disp_tema_agencia,
                                 "Tabela — Tema principal por agência (% sobre o total)")

# Tabela — Plataformas (múltiplas menções)
disp_plataformas <- tab_plataformas |>
  transmute(Plataforma = categoria, n, `%` = pct_chr(pct))
ft_plataformas <- tabela_artigo(disp_plataformas,
                                "Tabela — Plataformas de circulação (múltiplas menções; soma > 100%)")

# Tabela — Atores mobilizados (múltiplas menções)
disp_atores <- tab_atores |>
  transmute(`Ator / instituição` = categoria, n, `%` = pct_chr(pct))
ft_atores <- tabela_artigo(disp_atores,
                           "Tabela — Atores e instituições mobilizados (múltiplas menções)")

# Tabela — Valência
disp_valencia <- tab_valencia |>
  transmute(`Direcionamento da pauta` = valencia, n, `%` = pct_chr(pct))
ft_valencia <- tabela_artigo(disp_valencia,
                             "Tabela — Valência em relação à proteção ambiental")

# Tabela — Técnica de desinformação (base aplicável)
disp_tecnica <- tab_tecnica |>
  transmute(`Técnica de desinformação` = tecnica_lab, n, `%` = pct_chr(pct))
ft_tecnica <- tabela_artigo(disp_tecnica,
                            "Tabela — Técnica de desinformação (exclui checagens de discurso político)")

# Tabela — Narrativas (múltiplas menções)
disp_narrativas <- tab_narrativas |>
  transmute(Narrativa = categoria, n, `%` = pct_chr(pct))
ft_narrativas <- tabela_artigo(disp_narrativas,
                               "Tabela — Narrativas predominantes (múltiplas menções)")

# Visualize qualquer uma no RStudio, ex.:  ft_tema_agencia

# ---------------------------------------------------------------------
# 10. GRÁFICOS EM PASTEL
# ---------------------------------------------------------------------

# 10.1 Tema principal — barras horizontais ordenadas (frequência simples)
g_tema <- tab_tema |>
  ggplot(aes(x = n, y = reorder(tema, n))) +
  geom_col(fill = pastel_unico, width = .72) +
  geom_text(aes(label = n), hjust = -0.2, size = 3.3, color = "grey30") +
  scale_x_continuous(expand = expansion(mult = c(0, .12))) +
  labs(title = "Temas em disputa na desinformação ambiental amazônica",
       x = "Nº de checagens", y = NULL,
       caption = "Fonte: elaboração própria (2026). n = 261.") +
  tema_artigo()
print(g_tema)

# 10.2 Tema x ano — BARRAS EMPILHADAS em pastel (substitui a área do bloco 5)
g_tema_ano <- dados_graf |>
  ggplot(aes(x = factor(ano), y = n, fill = tema_graf)) +
  geom_col(width = .78, color = "white", linewidth = .2) +
  scale_fill_manual(values = pal_pastel) +
  labs(title = "Temáticas da desinformação ambiental por ano",
       x = NULL, y = "Nº de checagens", fill = NULL,
       caption = "Fonte: elaboração própria (2026).") +
  tema_artigo() +
  theme(axis.text.x = element_text(angle = 0))
print(g_tema_ano)

# 10.3 Plataformas — barras horizontais (múltiplas menções)
g_plataformas <- tab_plataformas |>
  ggplot(aes(x = n, y = reorder(categoria, n))) +
  geom_col(fill = "#F6C6AD", width = .72) +
  geom_text(aes(label = paste0(n, " (", pct, "%)")),
            hjust = -0.1, size = 3, color = "grey30") +
  scale_x_continuous(expand = expansion(mult = c(0, .18))) +
  labs(title = "Plataformas de circulação dos conteúdos checados",
       x = "Nº de menções", y = NULL,
       caption = "Múltiplas menções por checagem. Fonte: elaboração própria (2026).") +
  tema_artigo()
print(g_plataformas)

# 10.4 Narrativas — barras horizontais (múltiplas menções)
g_narrativas <- tab_narrativas |>
  ggplot(aes(x = n, y = reorder(categoria, n))) +
  geom_col(fill = "#E7B7D8", width = .72) +
  geom_text(aes(label = paste0(n, " (", pct, "%)")),
            hjust = -0.1, size = 3, color = "grey30") +
  scale_x_continuous(expand = expansion(mult = c(0, .2))) +
  labs(title = "Narrativas predominantes",
       x = "Nº de menções", y = NULL,
       caption = "Múltiplas menções por checagem. Fonte: elaboração própria (2026).") +
  tema_artigo()
print(g_narrativas)

# 10.5 Valência por gestão governamental — barras agrupadas em pastel
g_val_gestao <- val_por_gestao |>
  ggplot(aes(x = gestao, y = pct, fill = valencia)) +
  geom_col(position = position_dodge(width = .8), width = .72) +
  scale_fill_manual(values = c("Contrária à proteção ambiental" = "#F5B7B1",
                               "Favorável à proteção ambiental" = "#A8D5BA",
                               "Ambígua / não se aplica"        = "#F7E1A0")) +
  labs(title = "Direcionamento da desinformação por gestão acionada",
       x = NULL, y = "% dentro da gestão", fill = NULL,
       caption = "Fonte: elaboração própria (2026).") +
  tema_artigo()
print(g_val_gestao)

# 10.6 Técnica de desinformação — barras horizontais
g_tecnica <- tab_tecnica |>
  ggplot(aes(x = n, y = reorder(tecnica_lab, n))) +
  geom_col(fill = "#B8D0EB", width = .72) +
  geom_text(aes(label = n), hjust = -0.2, size = 3.3, color = "grey30") +
  scale_x_continuous(expand = expansion(mult = c(0, .12))) +
  labs(title = "Técnicas de desinformação (conteúdo viral)",
       x = "Nº de checagens", y = NULL,
       caption = "Exclui checagens de discurso político. Fonte: elaboração própria (2026).") +
  tema_artigo()
print(g_tecnica)

# ---------------------------------------------------------------------
# 11. EXPORTAR TABELAS E GRÁFICOS EM ARQUIVOS
# ---------------------------------------------------------------------

# 11.1 Todas as tabelas em um único .docx (cada uma em uma página)
lista_ft <- list(
  "Veracidade"        = ft_veracidade,
  "Tema principal"    = ft_tema,
  "Tema por agencia"  = ft_tema_agencia,
  "Plataformas"       = ft_plataformas,
  "Atores"            = ft_atores,
  "Valencia"          = ft_valencia,
  "Tecnica"           = ft_tecnica,
  "Narrativas"        = ft_narrativas
)

doc <- read_docx()
for (nome in names(lista_ft)) {
  doc <- doc |>
    body_add_flextable(lista_ft[[nome]]) |>
    body_add_par(" ") |>
    body_add_break()
}
print(doc, target = "tabelas_artigo.docx")
message("Tabelas exportadas em: tabelas_artigo.docx")

# 11.2 Gráficos em PNG (300 dpi)
ggsave("fig_tema.png",        g_tema,        width = 8, height = 5, dpi = 300)
ggsave("fig_tema_ano.png",    g_tema_ano,    width = 9, height = 5, dpi = 300)
ggsave("fig_plataformas.png", g_plataformas, width = 8, height = 5, dpi = 300)
ggsave("fig_narrativas.png",  g_narrativas,  width = 8, height = 5, dpi = 300)
ggsave("fig_val_gestao.png",  g_val_gestao,  width = 8, height = 5, dpi = 300)
ggsave("fig_tecnica.png",     g_tecnica,     width = 8, height = 5, dpi = 300)

# =====================================================================
# 12. ANÁLISES ADICIONAIS DE ANÁLISE DE CONTEÚDO
# =====================================================================

# ---------------------------------------------------------------------
# 12.1 TESTES DE ASSOCIAÇÃO (qui-quadrado + V de Cramér)
# Avaliam se duas dimensões categóricas estão associadas e a força dessa
# associação. ATENÇÃO: com muitas categorias há células de baixa
# frequência; por isso usamos p-valor por simulação de Monte Carlo.
# O V de Cramér varia de 0 (nenhuma) a 1 (associação total).
# ---------------------------------------------------------------------

cramer_v <- function(linha, coluna, dados = get("dados", envir = .GlobalEnv)) {
  tab <- table(dados[[linha]], dados[[coluna]])
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  chi <- suppressWarnings(
    chisq.test(tab, simulate.p.value = TRUE, B = 5000))
  n <- sum(tab); k <- min(dim(tab)) - 1
  v <- sqrt(as.numeric(chi$statistic) / (n * k))
  list(par = paste(linha, "x", coluna),
       qui_quadrado = round(as.numeric(chi$statistic), 2),
       p_valor = signif(chi$p.value, 3),
       V_de_Cramer = round(v, 3),
       tabela = tab)
}

# Precisamos de rótulos legíveis também p/ tema e gestão dominante:
dados <- dados |>
  mutate(
    tema_lab = tema,   # já rotulado
    gestao_dominante = case_when(
      gestao_lula_iii == 1 ~ "Lula III",
      gestao_bolsonaro == 1 ~ "Bolsonaro",
      gestao_temer == 1 ~ "Temer",
      gestao_dilma == 1 ~ "Dilma",
      TRUE ~ NA_character_)
  )

assoc_tema_valencia   <- cramer_v("tema_lab", "valencia")
assoc_agencia_verac   <- cramer_v("agencia", "veracidade")
assoc_gestao_valencia <- cramer_v("gestao_dominante", "valencia")
assoc_atorc_valencia  <- cramer_v("ator_central_lab", "valencia")

print(assoc_tema_valencia[1:4])
print(assoc_agencia_verac[1:4])
print(assoc_gestao_valencia[1:4])
print(assoc_atorc_valencia[1:4])

# ---------------------------------------------------------------------
# 12.2 ANÁLISE DE CORRESPONDÊNCIA (CA)
# Mapeia, em um plano bidimensional, a associação entre TEMA e ATOR
# CENTRAL: temas e atores que aparecem próximos tendem a co-ocorrer.
# Técnica clássica em análise de conteúdo para visualizar a estrutura
# das associações entre duas variáveis categóricas.
# ---------------------------------------------------------------------
library(FactoMineR)
library(factoextra)

ct_tema_ator <- table(dados$tema, dados$ator_central_lab)
ct_tema_ator <- ct_tema_ator[rowSums(ct_tema_ator) > 0,
                             colSums(ct_tema_ator) > 0]

ca_res <- CA(ct_tema_ator, graph = FALSE)

g_ca <- fviz_ca_biplot(ca_res, repel = TRUE,
                       col.row = "#8DA9C4", col.col = "#C08497") +
  labs(title = "Análise de correspondência: tema x ator central",
       caption = "Fonte: elaboração própria (2026).") +
  tema_artigo()
print(g_ca)
ggsave("fig_correspondencia.png", g_ca, width = 8.5, height = 6, dpi = 300)

# Rótulos curtos só para o gráfico de correspondência (evita sobreposição)
tema_curto <- c(
  "Queimadas e incêndios" = "Queimadas",
  "Desmatamento" = "Desmatamento",
  "Mudanças climáticas / clima" = "Clima",
  "COP30 e governança climática internacional" = "COP30/gov. clim.",
  "Petróleo e Foz do Amazonas" = "Petróleo/Foz",
  "Infraestrutura — BR-319" = "BR-319",
  "Infraestrutura — Ferrogrão" = "Ferrogrão",
  "Garimpo e mineração" = "Garimpo",
  "Povos indígenas e territórios tradicionais" = "Povos indígenas",
  "Biodiversidade, fauna e flora" = "Biodiversidade",
  "Outro" = "Outro tema")

ator_curto <- c(
  "Governo federal / Presidência" = "Gov. federal",
  "Governos estaduais/municipais" = "Gov. estad./munic.",
  "Órgãos ambientais" = "Órgãos ambientais",
  "Judiciário / STF" = "Judiciário/STF",
  "Congresso / parlamentares" = "Congresso",
  "ONGs e ambientalistas" = "ONGs",
  "Organismos internacionais" = "Org. internac.",
  "Governos/autoridades estrangeiras" = "Gov. estrangeiros",
  "Celebridades e influenciadores" = "Celebridades",
  "Empresas e setor produtivo" = "Empresas",
  "Povos indígenas e lideranças" = "Povos ind. (lideranças)",
  "Cientistas, universidades e imprensa" = "Cientistas/imprensa")

ct_tema_ator <- table(
  tema_curto[as.character(dados$tema)],
  ator_curto[as.character(dados$ator_central_lab)]
)
ct_tema_ator <- ct_tema_ator[rowSums(ct_tema_ator) > 0,
                             colSums(ct_tema_ator) > 0]

ca_res <- CA(ct_tema_ator, graph = FALSE)

options(ggrepel.max.overlaps = Inf)   # não descarta nenhum rótulo
g_ca <- fviz_ca_biplot(
  ca_res, repel = TRUE, labelsize = 3.3,
  col.row = "black", col.col = "red",
  pointsize = 2.2
) +
  labs(title = "Análise de correspondência: tema x ator central",
       caption = "Fonte: elaboração própria (2026).") +
  tema_artigo()
print(g_ca)

# Tela maior + margem: mais espaço para o repel afastar os rótulos
ggsave("fig_correspondencia.png", g_ca,
       width = 11, height = 8.5, dpi = 300)


# Inércia explicada por cada dimensão (quanto do padrão o gráfico capta):
print(round(ca_res$eig, 2))

# ---------------------------------------------------------------------
# 12.3 MAPA DE CALOR DA CO-OCORRÊNCIA DE NARRATIVAS
# Visualiza a matriz 'coocorrencia' (bloco E da PARTE 1): quais narrativas
# aparecem juntas na mesma checagem.
# ---------------------------------------------------------------------
co_long <- as.data.frame(as.table(coocorrencia)) |>
  setNames(c("narrativa_a", "narrativa_b", "freq"))

g_coocor <- ggplot(co_long, aes(narrativa_a, narrativa_b, fill = freq)) +
  geom_tile(color = "white", linewidth = .4) +
  geom_text(aes(label = freq), size = 2.8, color = "grey25") +
  scale_fill_gradient(low = "#F3F6F4", high = "#8FBFA8") +
  labs(title = "Co-ocorrência entre narrativas",
       x = NULL, y = NULL, fill = "Nº de checagens",
       caption = "Diagonal = total de cada narrativa. Fonte: elaboração própria (2026).") +
  tema_artigo() +
  theme(axis.text.x = element_text(angle = 40, hjust = 1),
        panel.grid = element_blank())
print(g_coocor)
ggsave("fig_coocorrencia.png", g_coocor, width = 8.5, height = 7, dpi = 300)

# ---------------------------------------------------------------------
# 12.4 AGRUPAMENTO DE NARRATIVAS POR CO-OCORRÊNCIA (opcional)
# Cluster hierárquico sobre a distância derivada da co-ocorrência:
# sugere blocos de narrativas que "andam juntas".
# ---------------------------------------------------------------------
co_norm <- coocorrencia / max(coocorrencia)
dist_narr <- as.dist(1 - co_norm)
hc <- hclust(dist_narr, method = "average")
plot(hc, main = "Agrupamento de narrativas por co-ocorrência",
     xlab = "", sub = "", cex = .8)

# =====================================================================
# FIM DA PARTE 2
# =====================================================================


# =====================================================================
# 12.5 – 12.8  ANÁLISES ESTRUTURAIS ADICIONAIS
# Mesma família do agrupamento por co-ocorrência (12.4): revelam como as
# categorias codificadas se relacionam. Todas são descritivas/exploratórias
# sobre o corpus codificado — não são inferência causal nem generalização
# para além das checagens recuperadas pelos termos de busca.
#
# Pacotes (rode uma vez):
# install.packages(c("igraph","ggraph","pheatmap","circlize"))
# =====================================================================

# Rótulos curtos reaproveitados nesta seção -------------------------------
narr_curto <- c(
  "Negacionismo científico-climático"      = "Negacionismo",
  "Teorias conspiratórias"                 = "Conspiração",
  "Deslegitimação de instituições"         = "Deslegitimação",
  "Disputa sobre grandes projetos"         = "Grandes projetos",
  "Conflitos sobre povos indígenas"        = "Povos indígenas",
  "Soberania / internacionalização"        = "Soberania",
  "Atribuição/desvio de responsabilidade"  = "Desvio de resp.",
  "Minimização ou exaltação"               = "Minim./exalt.",
  "Outra narrativa"                        = "Outra")

tema_curto2 <- c(
  "Queimadas e incêndios" = "Queimadas",
  "Desmatamento" = "Desmatamento",
  "Mudanças climáticas / clima" = "Clima",
  "COP30 e governança climática internacional" = "COP30",
  "Petróleo e Foz do Amazonas" = "Petróleo/Foz",
  "Infraestrutura — BR-319" = "BR-319",
  "Infraestrutura — Ferrogrão" = "Ferrogrão",
  "Garimpo e mineração" = "Garimpo",
  "Povos indígenas e territórios tradicionais" = "Povos indígenas",
  "Biodiversidade, fauna e flora" = "Biodiversidade",
  "Outro" = "Outro")

# ---------------------------------------------------------------------
# 12.5 REDE DE CO-OCORRÊNCIA DE NARRATIVAS  (a "irmã bonita" do dendrograma)
# Nós = narrativas (tamanho = frequência); arestas = co-ocorrência na mesma
# checagem (espessura = nº de vezes que aparecem juntas).
# ---------------------------------------------------------------------
library(igraph)
library(ggraph)

co <- coocorrencia
freq_narr <- diag(co)                 # frequência de cada narrativa
diag(co) <- 0                          # zera a diagonal (só pares)
rownames(co) <- colnames(co) <- narr_curto[rownames(co)]
names(freq_narr) <- narr_curto[names(freq_narr)]

g_net <- graph_from_adjacency_matrix(co, mode = "undirected", weighted = TRUE)
V(g_net)$freq <- freq_narr[V(g_net)$name]
g_net <- delete_edges(g_net, E(g_net)[weight < 2])   # oculta pares raros; ajuste o limiar

set.seed(42)
rede_narrativas <- ggraph(g_net, layout = "fr") +
  geom_edge_link(aes(width = weight), color = "#B9CBB8", alpha = .7) +
  geom_node_point(aes(size = freq), color = "#8FBFA8") +
  geom_node_text(aes(label = name), repel = TRUE, size = 3.3, color = "grey20") +
  scale_edge_width(range = c(.4, 3.2), name = "Co-ocorrências") +
  scale_size(range = c(4, 16), name = "Frequência") +
  labs(title = "Rede de co-ocorrência entre narrativas",
       caption = "Arestas = narrativas presentes na mesma checagem. Fonte: elaboração própria (2026).") +
  theme_void(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(color = "grey40", hjust = 0),
        legend.position = "right")
print(rede_narrativas)
ggsave("fig_rede_narrativas.png", rede_narrativas, width = 9, height = 6.5, dpi = 300)

# ---------------------------------------------------------------------
# 12.6 HEATMAP CLUSTERIZADO — NARRATIVAS x TEMAS
# Estende o agrupamento a duas dimensões: agrupa, ao mesmo tempo, narrativas
# semelhantes (linhas) e temas semelhantes (colunas), com dendrogramas nas
# margens. Mostra em que temas cada narrativa se concentra.
# ---------------------------------------------------------------------
library(pheatmap)

m_nt <- sapply(levels(dados$tema), function(tm) {
  sub <- dados[!is.na(dados$tema) & dados$tema == tm, , drop = FALSE]
  colSums(sub[, vars_narrativas, drop = FALSE] == 1, na.rm = TRUE)
})
rownames(m_nt) <- narr_curto[rot_narrativas[rownames(m_nt)]]
colnames(m_nt) <- tema_curto2[colnames(m_nt)]
m_nt <- m_nt[, colSums(m_nt) > 0, drop = FALSE]     # remove temas sem narrativa

pheatmap(m_nt,
         color = colorRampPalette(c("#F5F1EA", "#E7B7D8", "#B57BA6"))(50),
         clustering_method = "average",
         display_numbers = TRUE, number_format = "%.0f",
         number_color = "grey30", border_color = "white",
         fontsize = 9, angle_col = 45,
         main = "Concentração das narrativas por tema",
         filename = "fig_heatmap_narr_tema.png",
         width = 9, height = 6)
# (filename salva direto em PNG; remova a linha 'filename=' p/ ver na tela)

# ---------------------------------------------------------------------
# 12.7 ANÁLISE DE CORRESPONDÊNCIA MÚLTIPLA (MCA)
# Generaliza a CA (12.2) para VÁRIAS variáveis categóricas ao mesmo tempo:
# posiciona, num único plano, as categorias de tema, valência, ator central,
# formato e técnica. Categorias próximas tendem a caracterizar as mesmas
# checagens — um "mapa" da estrutura do material codificado.
# ---------------------------------------------------------------------
library(FactoMineR)
library(factoextra)

# técnica tem NA legítimo (discurso político) -> vira um nível próprio
add_na_nivel <- function(f, lab) { f <- as.character(f); f[is.na(f)] <- lab; factor(f) }

df_mca <- dados |>
  transmute(
    Tema     = tema,
    Valencia = valencia,
    Ator     = ator_central_lab,
    Formato  = formato_lab,
    Tecnica  = add_na_nivel(tecnica_lab, "Discurso político")
  ) |>
  drop_na(Tema, Valencia, Ator, Formato)

mca_res <- MCA(df_mca, graph = FALSE)

mapa_mca <- fviz_mca_var(mca_res, repel = TRUE, labelsize = 3,
                         col.var = "cos2", gradient.cols = c("#C9D6C3", "#8DA9C4", "#C08497")) +
  labs(title = "Análise de correspondência múltipla das dimensões codificadas",
       caption = "Fonte: elaboração própria (2026).") +
  tema_artigo()
print(mapa_mca)
ggsave("fig_mca.png", mapa_mca, width = 10, height = 8, dpi = 300)

# Quanto cada dimensão do gráfico capta (scree):
print(round(mca_res$eig, 2))
# fviz_screeplot(mca_res)   # opcional

# ---------------------------------------------------------------------
# 12.8 DIAGRAMA DE CORDAS — NARRATIVA x GESTÃO  (bônus visual)
# Liga cada narrativa às gestões governamentais acionadas: a largura da
# corda indica quantas checagens combinam aquela narrativa e aquela gestão.
# Diálogo direto com a pergunta de pesquisa (que narrativa serve a quem).
# ---------------------------------------------------------------------
library(circlize)

gestao_curto <- c(gestao_dilma = "Dilma", gestao_temer = "Temer",
                  gestao_bolsonaro = "Bolsonaro", gestao_lula_iii = "Lula III")

mat_ng <- sapply(vars_gestoes, function(gv) {
  sub <- dados[dados[[gv]] == 1, , drop = FALSE]
  colSums(sub[, vars_narrativas, drop = FALSE] == 1, na.rm = TRUE)
})
rownames(mat_ng) <- narr_curto[rot_narrativas[rownames(mat_ng)]]
colnames(mat_ng) <- gestao_curto[colnames(mat_ng)]

grid_cores <- c(
  setNames(rep("#8FBFA8", nrow(mat_ng)), rownames(mat_ng)),   # narrativas
  Dilma = "#F7E1A0", Temer = "#F6C6AD", Bolsonaro = "#F5B7B1", `Lula III` = "#B8D0EB")

png("fig_cordas_narr_gestao.png", width = 2400, height = 2400, res = 300)
circos.clear()
circos.par(gap.after = c(rep(2, nrow(mat_ng) - 1), 8, rep(2, ncol(mat_ng) - 1), 8))
chordDiagram(mat_ng, grid.col = grid_cores, transparency = .25,
             annotationTrack = c("grid", "name"))
title("Narrativas por gestão governamental acionada")
dev.off()
circos.clear()
# Para ver na tela do RStudio, rode os comandos chordDiagram(...) sem o png()/dev.off().

# =====================================================================
# FIM DA PARTE 2 (estendida)
# =====================================================================
