# Desinformação ambiental e disputas políticas na Amazônia

Dados e código de replicação do capítulo **"Desinformação ambiental e disputas políticas na Amazônia: uma análise das checagens de fatos sobre clima, queimadas e COP 30"**, publicado na coletânea *Políticas ambientais na Amazônia: impasses entre desenvolvimento econômico e sustentabilidade* (PPGCP/UFPA).

**Autoria:** Naiara Sandi de Almeida Alcantara, Edirley Lago, Heitor Araújo do Nascimento, Leticia Américo e Sabrina Cruz.

---

## Sobre a pesquisa

O capítulo analisa como a desinformação foi usada nas disputas políticas envolvendo a Amazônia. O corpus reúne **261 checagens** publicadas por três iniciativas brasileiras de verificação de fatos entre **novembro de 2015 e fevereiro de 2026**:

| Agência | Checagens |
|---|---|
| Agência Lupa | 90 |
| Aos Fatos | 87 |
| Projeto Comprova | 84 |
| **Total** | **261** |

As checagens foram recuperadas nos portais das agências com as palavras-chave "Amazônia", "queimadas", "desmatamento", "COP30", "clima", "petróleo", "Foz do Amazonas", "BR-319", "Ferrogrão", "garimpo" e "indígenas". Depois passaram por limpeza, remoção de duplicatas e triagem manual.

A análise combina estatística descritiva e análise de conteúdo (Bardin, 1977; Sampaio; Lycarião, 2021). A unidade de análise é a checagem.

## Conteúdo do repositório

| Arquivo | Descrição |
|---|---|
| `BASEFINAL.xlsx` | Base de dados codificada. Aba `BASER`: 261 checagens × 55 variáveis. Aba `codebook_`: livro de códigos. |
| `analise_desinformacao.R` | Script em R que lê a base, aplica os rótulos do livro de códigos e produz as tabelas, os cruzamentos e os gráficos do capítulo. |

## Livro de códigos

O livro de códigos completo está na aba `codebook_` da planilha. As variáveis se organizam em cinco blocos:

| Bloco | Dimensão | Principais variáveis |
|---|---|---|
| A | Identificação | agência, URL, data, título, texto integral, rótulo original da agência e classificação padronizada pela pesquisa (falso; verdadeiro, mas; outro) |
| B | Temática | tema principal e tema secundário (queimadas, desmatamento, mudanças climáticas, COP30, petróleo e Foz do Amazonas, BR-319, Ferrogrão, garimpo, povos indígenas, biodiversidade, outro) |
| C | Política | atores mobilizados (múltiplas menções), ator central, valência em relação à proteção ambiental, gestões governamentais acionadas (Dilma, Temer, Bolsonaro, Lula III) e conflito político (campo aberto) |
| D | Comunicação | plataformas de circulação (múltiplas menções), formato e técnica de desinformação (tipologia de Wardle, 2017) |
| E | Narrativas | negacionismo científico-climático, teorias conspiratórias, deslegitimação de instituições, grandes projetos, conflitos sobre povos indígenas, soberania/internacionalização, atribuição de responsabilidade, minimização ou exaltação, outra narrativa |

As variáveis de múltiplas menções (atores, gestões, plataformas e narrativas) são dicotômicas (1 = presente; 0 = ausente). Por isso, os percentuais dessas dimensões somam mais de 100%.

## Como reproduzir as análises

1. Baixe ou clone o repositório e mantenha `BASEFINAL.xlsx` e `analise_desinformacao.R` na mesma pasta.
2. Instale os pacotes necessários no R:

```r
install.packages(c(
  "tidyverse", "readxl", "janitor", "scales",
  "FactoMineR", "factoextra", "pheatmap",
  "igraph", "ggraph", "circlize",
  "flextable", "officer"
))
```

3. Abra o script, defina a pasta do repositório como diretório de trabalho e execute-o do início ao fim:

```r
setwd("caminho/para/Cap_Desinformacao")
source("analise_desinformacao.R")
```

O script confere se a base tem 261 checagens e salva os gráficos em `.png` na pasta de trabalho.

## Desenho da codificação

A codificação foi conduzida por um único codificador e submetida a revisão por pares: outros integrantes da equipe examinaram as classificações, sinalizaram divergências e casos ambíguos, e esses casos foram reexaminados à luz do protocolo. Não foi calculada estatística de confiabilidade entre codificadores, porque o desenho não envolve múltiplos codificadores independentes.

## Limitações

- O corpus reúne apenas conteúdos que foram objeto de verificação pelas três agências selecionadas. Ele reflete o que essas iniciativas escolheram checar, e não a totalidade da desinformação ambiental em circulação.
- A checagem é um produto jornalístico sobre o conteúdo desinformativo, e não o conteúdo em si. As variáveis sobre plataformas, atores e valência descrevem o conteúdo tal como reconstruído e rotulado pelas agências.
- Os dados de 2026 cobrem apenas janeiro e fevereiro.

## Direitos sobre os textos das checagens

A coluna `texto` reproduz o texto integral das checagens, cujos direitos pertencem às respectivas agências (Agência Lupa, Aos Fatos e Projeto Comprova). Esse material é disponibilizado exclusivamente para fins de pesquisa e replicação. Os textos originais podem ser consultados nos endereços da coluna `url`.

## Como citar

ALCANTARA, Naiara Sandi de Almeida; LAGO, Edirley; NASCIMENTO, Heitor Araújo do; AMÉRICO, Leticia; CRUZ, Sabrina. Desinformação ambiental e disputas políticas na Amazônia: uma análise das checagens de fatos sobre clima, queimadas e COP 30. In: [ORGANIZADORES] (org.). *Políticas ambientais na Amazônia: impasses entre desenvolvimento econômico e sustentabilidade*. Belém: [EDITORA], [ANO]. p. [páginas].

Dados e código: https://github.com/NaiaraSandi1995/Cap_Desinformacao

## Contato

Naiara Sandi de Almeida Alcantara (PPGCP/UFPA): nayarasandy@ufpa.br
