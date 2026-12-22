# SisMEVAZ

Pacote R da metodologia MEVAZ, incluindo a interface interativa em Shiny.

## Requisito de versão

O [DESCRIPTION](DESCRIPTION) declara **R 4.2.0 ou posterior**. Os instaladores usam o `Rscript` disponível. A instalação depende também da compatibilidade das dependências com a versão do R e o sistema operacional.

## Instalação completa para usuários

Prepare a [base de dados e os pré-requisitos](../README.md#requisitos). A partir da raiz do repositório, escolha o instalador do seu sistema.

- Windows: dê duplo clique em `instalacao/windows/Instalar-SisMEVAZ.bat`.
- Linux/macOS: execute `./instalacao/linux/instalar_sismevaz.sh`.

No Windows, não é necessário usar o terminal. Uma única etapa instala o pacote, as dependências da interface, `hydrobr`,
`phylin` e o WhiteboxTools. Não é necessário abrir o RStudio.

## Interface interativa

Para o uso cotidiano:

- Windows: dê duplo clique em `abrir_interface/windows/Abrir-SisMEVAZ.bat`.
- Linux/macOS: execute `./abrir_interface/linux/abrir_sismevaz.sh`.

No R, com o diretório de trabalho na raiz do projeto, execute

```r
SisMEVAZ::SisMEVAZ_interativo(diretorio_de_dados = getwd())
```

O caminho informado deve apontar para o diretório que contém a pasta `dados`.

## Uso programático

As funções de cálculo recebem a própria pasta `dados/`. Execute o exemplo na raiz do projeto após preparar as entradas da rede em teste.

```r
library(SisMEVAZ)

SisMEVAZ_redeTeste(diretorio_de_dados = file.path(getwd(), "dados"))
SisMEVAZ_print_Sintese(
  diretorio_de_dados = file.path(getwd(), "dados"),
  versao_print = "redeTeste"
)
```

## Desenvolvimento

A interface está em `inst/shiny/` para ser distribuída dentro do pacote. Após
alterar funções documentadas, regenere a documentação com `roxygen2::roxygenise()` (ou, opcionalmente, `devtools::document()`).
