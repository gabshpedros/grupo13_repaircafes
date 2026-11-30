# Repair Cafés pelo mundo: o que dá para consertar?

**Grupo:** grupo13

**Banco de dados:** [Repair Cafes Worldwide](https://github.com/rfordatascience/tidytuesday/blob/main/data/2026/2026-04-07/readme.md) (TidyTuesday, 07/04/2026), com dados do [Repair Monitor](https://dashboard.repairmonitor.org/?language=en).

**Integrantes:**

- Igor Marcon
- Kevin Schelesting 
- Gabriele Henrique Pedro Sardá
- Gabriel
- Vinicius

**Apresentação:**

- Link do YouTube: *(em construção)*

## Estrutura do repositório

```
├── R/
│   ├── 01_importacao_limpeza.R   # baixa os dados, limpa e salva data/reparos.rds
│   └── 02_analise.R              # testes e modelos, salva data/resultados.rds
├── data/
│   ├── raw/                      # dados originais (não versionados, baixados pelo script)
│   ├── reparos.rds               # base tratada usada no relatório e no app
│   └── resultados.rds            # tabelas e testes da análise
├── relatorio/                    # relatório em Quarto (.qmd)
└── app/
    ├── app.R                     # interface e servidor do Shiny (10 abas)
    ├── funcoes.R                 # pacotes, dados e funções auxiliares
    └── dados/                    # cópia de reparos.rds e resultados.rds usada pelo app
```

## Como reproduzir

1. Abra o arquivo `grupo13_repaircafes.Rproj` no RStudio.
2. Rode `R/01_importacao_limpeza.R` para baixar e tratar os dados.
3. Rode `R/02_analise.R` para gerar os resultados da análise.
4. Para abrir o app: `shiny::runApp("app")`. 

## Declaração de uso de IA

Em conformidade com as diretrizes da disciplina, declara-se que ferramentas de inteligência artificial generativa foram utilizadas como apoio em diferentes etapas do projeto.

Na elaboração do relatório, as ferramentas foram utilizadas como suporte à estruturação do documento em Quarto Markdown, à revisão da redação acadêmica e à depuração de código R para visualização de dados. Todas as análises estatísticas, interpretações e validações dos resultados foram conduzidas e verificadas pelos integrantes do grupo.

No desenvolvimento do aplicativo Shiny, foram utilizadas pontualmente as ferramentas Claude (Anthropic) e Google AI Studio, com o objetivo de otimizar duas tarefas:

1. Elaboração de comentários explicativos no código do aplicativo (`app/app.R` e `app/funcoes.R`);
2. Revisão dos nomes, textos e acentuação dos elementos exibidos na interface, como títulos, abas, rótulos e legendas.

A estrutura do aplicativo, a lógica de programação, a elaboração dos gráficos e a definição do conteúdo apresentado em cada aba foram desenvolvidas pelo grupo. Todas as sugestões fornecidas pelas ferramentas foram lidas, revisadas e verificadas pelos integrantes antes de sua incorporação à versão final.

O uso da inteligência artificial ficou restrito ao apoio técnico, textual e de documentação, não substituindo a participação do grupo nas decisões, no desenvolvimento e na validação do projeto.

### Prompt utilizado no desenvolvimento do aplicativo

O texto original não foi armazenado. Portanto, o prompt abaixo foi reconstruído pelo grupo com base na solicitação realizada às ferramentas:

> Vou te mandar o código de um aplicativo Shiny em R. Não mude a lógica, os nomes das funções nem o funcionamento do app. Quero só duas coisas: 
(1) adicione comentários curtos, em português, explicando o que cada parte do código faz; 
(2) corrija os nomes e a acentuação dos textos que aparecem para o usuário (títulos, abas, rótulos e legendas). 
Me devolva o código completo com essas alterações.


