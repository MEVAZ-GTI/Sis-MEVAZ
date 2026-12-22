A Metodologia para o Cálculo de Vazões (MEVAZ) é a metodologia oficial para a estimativa das séries de vazões afluentes aos reservatórios no Ceará e de sua oferta hídrica de longo prazo.

Este repositório contém o pacote R `SisMEVAZ` e sua interface web em R/Shiny. O código fica concentrado em `SisMEVAZ/`, enquanto os dados operacionais permanecem na pasta `dados/`, fora do pacote.

## Requisitos

- [R](https://cran.r-project.org/) **4.2.0 ou posterior**, conforme o [DESCRIPTION](SisMEVAZ/DESCRIPTION).
- Navegador atualizado, internet para a instalação e 10 a 15 GB de espaço livre recomendado.
- [Base de dados do Sis-MEVAZ](https://drive.google.com/drive/u/4/folders/15mRYs24cTWXQQ3eAYL6quIRyxJnBcDGx), distribuída separadamente do Git.

O mínimo declarado pelo pacote é 4.2.0. Os scripts usam o `Rscript` encontrado no computador, sem exigir uma versão exata. A instalação também depende de versões compatíveis dos pacotes R e das bibliotecas do sistema. Para conferir qual versão será usada pelo terminal, execute `Rscript --version`.

## Preparação

Baixe o projeto pelo [GitHub](https://github.com/MEVAZ-GTI/Sis-MEVAZ) ou use Git no terminal.

```bash
git clone https://github.com/MEVAZ-GTI/Sis-MEVAZ.git
cd Sis-MEVAZ
```

Descompacte a base na raiz do projeto. A pasta `dados/` deve ficar ao lado de `SisMEVAZ/` e conter `Dados_fixos`, `Plu_ETP`, `RededeReservatorios_consolidada` e `RededeReservatorios_em_teste`.

## Instalação e abertura do painel

Os instaladores incluem o pacote, a interface Shiny, as dependências e o WhiteboxTools. O uso do RStudio é opcional.

### Windows

1. Dê duplo clique em `instalacao/windows/Instalar-SisMEVAZ.bat` e aguarde a conclusão.
2. Para abrir o painel, dê duplo clique em `abrir_interface/windows/Abrir-SisMEVAZ.bat`.

### Linux e macOS

Na raiz do projeto, execute os comandos de instalação.

```bash
chmod +x instalacao/linux/instalar_sismevaz.sh abrir_interface/linux/abrir_sismevaz.sh
./instalacao/linux/instalar_sismevaz.sh
```

Para abrir o painel, execute `./abrir_interface/linux/abrir_sismevaz.sh`.

### Acesso pelo navegador

Antes de iniciar, confira se a porta 8082 está livre. Os iniciadores podem encerrar o processo que estiver usando essa porta.

Acesse <http://localhost:8082>. Para encerrar, feche a janela do iniciador no Windows ou pressione `Ctrl+C` no terminal no Linux e macOS.

Para abrir a interface diretamente pelo R ou executar uma simulação sem o painel, consulte o [guia do pacote](SisMEVAZ/README.md).

## Estrutura do repositório

| Pasta | Conteúdo |
| --- | --- |
| `SisMEVAZ/R/` | Funções do pacote R e back-end de cálculo |
| `SisMEVAZ/inst/shiny/` | Interface web em R/Shiny |
| `instalacao/instalar_sismevaz.R` | Lógica comum usada pelos instaladores |
| `instalacao/windows/` | Instalador para Windows |
| `instalacao/linux/` | Instalador para Linux/macOS |
| `abrir_interface/windows/` | Iniciador da interface no Windows |
| `abrir_interface/linux/` | Iniciador da interface no Linux/macOS |
| `dados/` | Bases fixas, entradas, saídas e versões históricas |

Os arquivos geoespaciais intermediários são criados no diretório
temporário do sistema durante a execução e removidos quando o aplicativo
é encerrado. As entradas e os resultados da simulação continuam sendo
gravados em `dados/RededeReservatorios_em_teste/`.

## Solução de problemas

- **Rscript não encontrado** — confira se o R está instalado e se o executável está no PATH.
- **Instalação incompleta** — confira a versão exibida pelo instalador e a primeira mensagem de erro sobre dependências. Após corrigir a causa, execute o instalador novamente.
- **Pasta de dados não encontrada** — verifique se existe `dados/Dados_fixos` na raiz do projeto e se a extração criou uma pasta `dados` extra.
