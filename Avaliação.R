## Avaliação - Métodos Quantitativos 2

### Questão 1

#### Importando a base de dados

library(readxl)

url <- "https://raw.githubusercontent.com/yuri-azevedo/Dataframes/main/DataframeAval1.xlsx"

download.file(url, destfile = "DataframeAval1.xlsx", mode = "wb")

DataframeAval1 <- read_excel("DataframeAval1.xlsx")

View(DataframeAval1)

options(scipen = 999)

#### Testando a normalidade

shapiro.test(DataframeAval1$PreCovid)

shapiro.test(DataframeAval1$PosCovid)

### Item A - Média

mean(DataframeAval1$PreCovid)
mean(DataframeAval1$PosCovid)

### Item B - Teste T-Student

t.test(DataframeAval1$PreCovid, DataframeAval1$PosCovid, paired = T)


### Questão 2

#### Importando a base de dados

library(readxl)

url <- "https://raw.githubusercontent.com/yuri-azevedo/Dataframes/main/DataframeAval2.xlsx"

download.file(url, destfile = "DataframeAval2.xlsx", mode = "wb")

DataframeAval2 <- read_excel("DataframeAval2.xlsx")

View(DataframeAval2)

options(scipen = 999)

### Item A - Análise de Correlação

shapiro.test(DataframeAval2$Tamanho)
shapiro.test(DataframeAval2$MTB)
shapiro.test(DataframeAval2$ROE)
shapiro.test(DataframeAval2$Alavancagem)
shapiro.test(DataframeAval2$ESG)

cor.test(DataframeAval2$Alavancagem, DataframeAval2$Tamanho, method = "spearman")
cor.test(DataframeAval2$Alavancagem, DataframeAval2$MTB, method = "spearman")
cor.test(DataframeAval2$Alavancagem, DataframeAval2$ROE, method = "spearman")
cor.test(DataframeAval2$Alavancagem, DataframeAval2$ESG, method = "spearman")

### Item B - Regressão com Dados em Painel

#### Instalação e Carregamento de Pacotes

install.packages("plm")
install.packages("stargazer")
install.packages("lmtest")
install.packages("tseries")

library(plm)
library(stargazer)
library(lmtest)
library(tseries)

#### Estimando os Modelos (EF, EA e pooled)


painelfixo <- plm(Alavancagem ~ ESG + ROE + MTB + Tamanho, 
                  DataframeAval2, 
                  index = c("ID", "ANO"),
                  model = "within")


summary(painelfixo)

painelaleatorio <- plm(Alavancagem ~ ESG + ROE + MTB + Tamanho, 
                  DataframeAval2, 
                  index = c("ID", "ANO"),
                  model = "random")


summary(painelaleatorio)

modelopooled <- plm(Alavancagem ~ ESG + ROE + MTB + Tamanho, 
                       DataframeAval2, 
                       model = "pooling")


summary(modelopooled)


#### Identificando o modelo adequado

### Efeitos aleatórios ou pooled

plmtest(modelopooled, type = c("bp"))

### Efeitos fixos ou pooled

pFtest(painelfixo, modelopooled)

### Efeitos fixos ou aleatórios

phtest(painelfixo, painelaleatorio)

#### Testando os pressupostos

### Autocorrelação serial

pbgtest(painelaleatorio)

### Heterocedasticidade

bptest(painelaleatorio)

### Controlando para Heterocedasticidade

painelaleatorio_robusto <- coeftest(painelaleatorio, vcovHC)

painelaleatorio_robusto

## Exportando Estimação

library(stargazer)

stargazer(painelaleatorio_robusto, type = "html", out = "painelaleatorio_robusto.html")

### Descobrindo o diretório onde foi salvo

getwd()





