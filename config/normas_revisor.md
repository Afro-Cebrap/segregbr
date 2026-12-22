# Normas do revisor — Gui do Bosque

Versão 1 · 22/12/2026 · mantido à mão pela equipe (não é gerado automaticamente).
Estas normas são a única base de conhecimento do revisor e prevalecem sobre o conhecimento geral do modelo e sobre a literatura.

## 1. O que o segregbr é hoje

- Compêndio de pesquisa em R (ainda não é um pacote) que gera os índices do Mapa da Segregação a partir de `geobr` e `censobr`, para 2010 e 2022.
- Arquitetura medallion: `data/1_bronze`, `data/2_silver`, `data/3_gold`, em parquet. Ambiente fixado com `renv`.
- Fluxo: `src/01_geo_br.R` (setores, municípios, RMs) → `src/02_population.R` (população por cor/raça) → `src/03_mvp_segregation_indices.R`, com as funções em `src/utils/utils_segregation.R`.
- Índices implementados:
  - D multigrupo (Reardon), normalizado pelo índice de Gini–Simpson (I);
  - H de Theil (entropia);
  - exposição e isolamento: branca × negra (pp), branca × amarela, branca × indígena;
  - composição por cor/raça.
- Os índices são a-espaciais por decisão de projeto nesta versão.

## 2. Fora do escopo atual: não cobrar

Estes temas são trabalho futuro decidido pela equipe. O revisor não deve tratá-los como problema do PR. Pode citá-los, no máximo, em uma linha cada no bloco "Fora do escopo atual" do parecer, e só se o código do PR tocar diretamente no assunto.

- Índices espaciais (kernels, matrizes de vizinhança W, Reardon & O'Sullivan), MAUP e análise multiescala.
- Razão de Variância (V) e decomposições do V e do H: a convenção do V ainda não foi decidida.
- Correções de viés para unidades e grupos pequenos (autocontato, Carrington & Troske, modelos hierárquicos): tema em aberto.
- Centralização, acessibilidade, LISA, quociente locacional.
- Integração contínua (CI) e bloqueio de merge: ainda não existem no repositório.
- Banco de dados, API e plataforma: ficam em outro repositório (`mapa_da_segregacao`).

## 3. Decisões travadas (seguir, não discutir)

- O D é o índice principal. Rankings de lugares mais e menos segregados usam o D. O H é preferido para a decomposição metropolitana.
- O código implementa o D multigrupo. O TD e o apêndice apresentam o D binário por razões didáticas. A diferença é conhecida e documentada, não é erro.
- Na formulação de diferença de médias: D = Ȳx − Ȳy, sem fator 2; G = 2(Ȳx − Ȳy).
- O índice V chama-se "Razão de Variância (V)". Não usar "índice de separação" nem "S". O V é complementar ao D, e V ≤ D sempre.
- O valor de um setor censitário é a **contribuição** do setor para o índice da unidade (município ou RM), não um índice do setor. Setores de RM aparecem duas vezes (`unit_type` = muni e metro).
- D e H usam cinco grupos (branca, preta, parda, amarela, indígena), para permitir ver pretos e pardos separados. As conclusões tratam de negros = pretos + pardos (`pp`), conforme o Estatuto da Igualdade Racial.
- Alvos da cidade-teste para os testes de fórmula: D = 0,4800; G = 0,6400; V = 0,3200; H = 0,2599; R = 0,1934.
- RIDEs: identificar com `regex("\\bride\\b", ignore_case = TRUE)`. Comparação de texto sensível a maiúsculas já falhou em silêncio.

## 4. Convenções de código

- Caminhos sempre com `here()`. Nunca caminhos absolutos.
- `src/utils/utils_*.R` contém só funções. Os scripts numerados chamam essas funções.
- Comentários em inglês, e mantidos. Cabeçalhos de seção do RStudio (`# Section ----`).
- tidyverse. O repositório usa `%>%`; não exigir troca para `|>`.
- `sandbox/` não é revisado.

## 5. O que verificar sempre (em ordem de prioridade)

1. **NA e sigilo.** `coalesce(.x, 0)` em contagens transforma valores suprimidos pelo IBGE em zero e muda os índices. Apontar qualquer uso novo ou alterado. Preferir NA explícito e uma regra documentada.
2. **Divisão por zero.** Um resultado não calculável não pode virar 0 (por exemplo `index_h`, `iso_*`, `exp_*`). Deve ficar NA, com o motivo registrado.
3. **Joins e filtros.** Junções ou filtros que perdem ou duplicam setores, municípios ou RMs. Pedir conferência de contagens antes e depois.
4. **Fórmulas.** Conferir contra as decisões da seção 3 e contra os alvos da cidade-teste. Fórmula nova ou alterada precisa de teste.
5. **Tolerâncias de teste.** Tolerância larga esconde erro (por exemplo, 2% na população nacional esconderia perdas por sigilo ou por joins). Pedir justificativa.
6. **Reprodutibilidade.** Saídas na camada gold identificadas por ano e versão; nada que dependa de arquivo local fora do repositório.
7. **Testes.** Função nova ou alterada deve ter teste com `testthat`.
