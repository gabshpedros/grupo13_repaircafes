# Repair Cafés pelo mundo: o que dá para consertar?

**Grupo:** grupo13

**Banco de dados:** [Repair Cafes Worldwide](https://github.com/rfordatascience/tidytuesday/blob/main/data/2026/2026-04-07/readme.md) (TidyTuesday, 07/04/2026), com dados do [Repair Monitor](https://dashboard.repairmonitor.org/?language=en).

**Integrantes:**

- Igor Marcon
- Kevin Schelesting
- Gabriele Henrique Pedro Sardá
- Gabriel Monte Jorge
- Vinícius Eduardo Batista

**Apresentação:**

- Link App Shiny: https://gabshpedros.shinyapps.io/grupo13_repaircafes/
- Link do Video: https://drive.google.com/file/d/1GRlbikGFhgsNyXrdB0JEWnlZMrh2MN_m/view?usp=sharing

## Estrutura do repositório

```
├── R/
│   ├── 01_importacao_limpeza.R   # baixa os dados, limpa e salva data/reparos.rds
│   └── 02_analise.R              # testes e modelos, salva data/resultados.rds
├── data/
│   ├── raw/                      # dados originais (não versionados, baixados pelo script)
│   ├── reparos.rds               # base tratada usada no relatório e no app
│   ├── resultados.rds            # tabelas e testes da análise
│   └── resumo_limpeza.rds        # números da limpeza citados no relatório
├── relatorio/
│   ├── relatorio.qmd             # relatório em Quarto
│   ├── relatorio.html            # relatório renderizado
│   ├── referencias.bib           # referências bibliográficas (BibTeX)
│   └── abnt.csl                  # estilo de citação ABNT
├── app/
│   ├── app.R                     # aplicativo Shiny completo (10 abas)
│   └── dados/                    # cópia de reparos.rds e resultados.rds usada pelo app
├── grupo13_repaircafes.Rproj     # projeto do RStudio
├── .gitignore
└── README.md
```

## Como reproduzir

1. Abra o arquivo `grupo13_repaircafes.Rproj` no RStudio.
2. Rode `R/01_importacao_limpeza.R` para baixar e tratar os dados.
3. Rode `R/02_analise.R` para gerar os resultados da análise.
4. Copie os dados para a pasta do app:
   ```r
   file.copy(c("data/reparos.rds", "data/resultados.rds"), "app/dados", overwrite = TRUE)
   ```
5. Para gerar o relatório: `quarto render relatorio/relatorio.qmd`.
6. Para abrir o app: `shiny::runApp("app")`.

Pacotes usados: `tidyverse`, `broom`, `knitr`, `shiny`, `bslib`, `DT`, `maps` e `scales`.

## Declaração de uso de IA

Em conformidade com as diretrizes da disciplina, declara-se que ferramentas de inteligência artificial generativa foram utilizadas como apoio em diferentes etapas do projeto.

Na elaboração do relatório, as ferramentas foram utilizadas como suporte à revisão da redação acadêmica e à depuração de código R para visualização de dados. O Claude (Anthropic) também apoiou o grupo na conversão das referências bibliográficas para o formato BibTeX (`relatorio/referencias.bib`). Todas as análises estatísticas, interpretações e validações dos resultados foram conduzidas e verificadas pelos integrantes do grupo.

No desenvolvimento do aplicativo Shiny, foram utilizadas pontualmente as ferramentas Claude (Anthropic) e Google AI Studio, com o objetivo de otimizar duas tarefas:

1. Elaboração de comentários explicativos no código do aplicativo (`app/app.R`);
2. Revisão dos nomes, textos e acentuação dos elementos exibidos na interface, como títulos, abas, rótulos e legendas.

A estrutura do aplicativo, a lógica de programação, a elaboração dos gráficos e a definição do conteúdo apresentado em cada aba foram desenvolvidas pelo grupo. Todas as sugestões fornecidas pelas ferramentas foram lidas, revisadas e verificadas pelos integrantes antes de sua incorporação à versão final.

O uso da inteligência artificial ficou restrito ao apoio técnico, textual e de documentação, não substituindo a participação do grupo nas decisões, no desenvolvimento e na validação do projeto.

### Prompt utilizado no desenvolvimento do aplicativo

Conforme histórico de conversas das ferramentas utilizadas:

> Vou te enviar o código de um aplicativo Shiny em R (`app.R`), desenvolvido pelo nosso grupo. Preciso de apoio com duas tarefas, sem alterar o funcionamento do aplicativo.
>
> **Restrições:**
> - Não altere a lógica, a estrutura, os nomes de funções, objetos, inputs ou outputs.
> - Não adicione, remova ou reorganize abas, gráficos, tabelas ou filtros.
> - Não modifique cálculos, filtros de dados ou parâmetros dos gráficos.
>
> **Tarefa 1 :**
> Adicione comentários curtos e objetivos, em português, explicando o que cada bloco do código faz (carregamento dos dados, funções auxiliares, definição da interface, cada aba e cada parte do servidor). Os comentários devem ajudar quem lê o código pela primeira vez a entender sua organização.
>
> **Tarefa 2 :**
> Revise os textos exibidos ao usuário (títulos, nomes das abas, rótulos dos filtros, legendas, títulos de eixos e notas), corrigindo ortografia e acentuação e padronizando a escrita em português. Não altere o sentido dos textos.
>
> Ao final, devolva o código completo com essas alterações e uma lista resumida do que foi modificado.


