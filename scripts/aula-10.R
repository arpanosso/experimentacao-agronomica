# Data 07/12/2026
# Programado Por Alan Rodrigo Panosso
# Delineamento em Blocos Casualizados

# Carregando Pacotes
library(tidyverse)
library(readxl)
library(janitor)

# Ler o conjunto de dados
data_set_ins <- read_xlsx("data/inseticidas.xlsx") |>
  clean_names()

# Visualização
## resumo do Banco de dados
glimpse(data_set_ins)

# Visualização com o {skimr}
library(skimr)
skim(data_set_ins)

# Estatísticas Descritivas
# N
# Média
# Variancia
# Desv Pad
# Mediana
# Max
# Min
# CV
data_set_ins |>
  summarise(
    media = mean(y, na.rm=TRUE),
    n = n(),
    variancia = var(y, na.rm=TRUE),
    desv_pad = sd(y, na.rm=TRUE),
    med = median(y, na.rm=TRUE),
    menor = min(y, na.rm=TRUE),
    maior = max(y, na.rm=TRUE),
    cv = 100*desv_pad/media,
    epm = desv_pad/sqrt(n)
  ) |>
  t() # transposição da saída (tabela)


# Estatísticas Descritivas por TRAT
data_set_ins |>
  group_by(trat) |>
  summarise(
    media = mean(y, na.rm=TRUE),
    n = n(),
    variancia = var(y, na.rm=TRUE),
    desv_pad = sd(y, na.rm=TRUE),
    med = median(y, na.rm=TRUE),
    menor = min(y, na.rm=TRUE),
    maior = max(y, na.rm=TRUE),
    cv = 100*desv_pad/media,
    epm = desv_pad/sqrt(n)
  )

# Visualização do Histograma
data_set_ins |>
  ggplot(aes(x=y)) +
  geom_histogram(
    color="black",
    fill="lightgrey",
    bins = 7 # controla o número de retângulos
  ) +
  theme_bw()

# Boxplot
data_set_ins |>
  ggplot(aes(x=trat, y=y, fill=as_factor(trat)))+
  geom_boxplot() +
  geom_jitter(color = "red")+
  theme_bw()

# Criar o Modelo da ANOVA
## isolar y e trat
{
  y <- data_set_ins$yn1 # extraindo o yn "novo"
  trat <- as_factor(data_set_ins$trat)
  bloco <- as_factor(data_set_ins$bloco)

  ## Criando o modelo da ANOVA
  mod_ins <- aov(y ~ trat + bloco)
}
anova(mod_ins)


# Diagnósticos (testes da Pressuposições)
## Normalidade dos erros
### isolar os erros - studentizados e o valors preditos
rsn1 <- rstudent(mod_ins) # extraindo os resíduos
ypn1 <- predict(mod_ins) # extraindo os preditos

## salvar os valores no objeto data_frame
data_set_ins <- data_set_ins |>
  add_column(rsn1,ypn1)
glimpse(data_set_ins)

## Criar o hitograma dos resíduos
data_set_ins |>
  ggplot(aes(x=rsn1)) +
  geom_histogram(
    bins=12,
    color="black",
    fill="lightgray") +
  theme_bw()

# Resíduos vs Preditos (outliers)
data_set_ins |>
  ggplot(aes(x=ypn1, y=rsn1)) +
  geom_point() +
  geom_hline(
    yintercept = c(3.5,-3.5),
    color="red",
    linetype = "dashed")+
  theme_bw()


# QQ-Plot (Gráfico Quantil-Quantil)
data_set_ins |>
  ggplot(aes(sample = rsn1)) +
  geom_qq(color="blue") +
  geom_qq_line(colour = "red") +
  theme_bw()

# Identificação do Outlier
data_set_ins |>
  arrange((rsn))

## Ideal é substituir o "outleir" pelo valo predito na
## parcela ou seja 1711 por 1271, e após a substituição,
## criar o modelo e realizar a analise novamente.
data_set_ins <- data_set_ins |>
  mutate(
    yn = ifelse(rs > 3.5, yp, y),
    yn1 = ifelse(rsn < -3, ypn, yn)
  )


## testes de Normalidade
### Ho: Dados seguem a Distribuição Normal
### H1: Dados não seguem a Distribuição Normal
shapiro.test(rsn1)

## Demais teste de Normalidade
library(nortest)
lillie.test(rsn1)
ad.test(rsn1)
cvm.test(rsn1)

## Homocedasticidade (homegeneidade de variâncias)
library(lawstat)
# testes de normalidade
## H0: As variâncias são Homogêneas (homocedasticidade)
## H1: As variâncias Não são homogêneas (heterocedasticidade)
levene.test(y, trat, location = "mean")
## Se p-value < 0.05 - rejeitamos h0
# Concluímos ao nível de 5% de significância
# que as variâncias são iguais (homocedásticas)

levene.test(y, trat, location = "median")
# Conclusão: rejeitamos H0 ao nível de 1% de significância
# concluímos que os dados não são homocedásticos, ou seja, são
# heterocedásticos.

# Precisamos testar se a heterocedasticidade é
# regular ou irregular, portanto, verificar se a regressão
# linear Log(Var)=a + b Log(Med) é significativa.
# caso seja, deve-se usar a transformação
# Variavel Transformada: yt= y^(1-b/2)
# onde b é a estimativa do coeficiente angular da regressão
# HETEROCEDASTICIDADE for IRREGULAR, devemos utilizar
# um teste não paramétrico

## Teste de Bartlett
# propocionalidade entre as médias e as variâncias dos tratamentos
data_set_ins |>
  group_by(trat) |>
  summarise(
    log_med = log(mean(y, na.rm = TRUE)),
    log_var = log(var(y, na.rm = TRUE))
  ) |>
  ggplot(aes(x=log_med, y= log_var)) +
  geom_point() +
  theme_bw() +
  geom_smooth(method = "lm", se=FALSE, color="red")

## Análise de regressão linear
mod_reg <- lm(log_var ~log_med,
              data = data_set_ins |>
                group_by(trat) |>
                summarise(
                  log_med = log(mean(y, na.rm = TRUE)),
                  log_var = log(var(y, na.rm = TRUE))
                )
)
summary.lm(mod_reg)
# Extrair os coeficientes estimados na análise
# de regressão
a <- mod_reg$coefficients[[1]]
b <- mod_reg$coefficients[[2]]

# transformação dos dados
# Uma vez que a heterocesticidade foi regular
# o coeficiente b da análise de regresão foi
# significativo pelo test t ao nível de 1% de
# probabilidade, então, os dados podem ser transformados
# yt <- y^(1-b/2)

# Homogeneidade das Variâncias (Transformações - Box-Cox)
# A tranformação Box-Cox é uma das possíveis formas de
# contornar o problema de dados
# que não obedecem os pressupostos da análise de variância,
# como normalidade dos dados.
require(MASS)
boxcox(mod_ins,seq(-7,7,0.2))

# se lambda não difere de 1 = Homocedástico
# se lambda difere de 1 = Transformacao:
### Yt=Y^lambda    se lambda difere de 0
### Yt=log(Y) se lambda não difere de 0
# como lambda não diferiu de zero (0) utilizaremos
# a transformação logarítmica
# yt <- log(y)

box_cox <- boxcox(mod_ins)
tibble(
  lambda = box_cox$x,
  log_likelihood = box_cox$y
) |> arrange(desc(log_likelihood))

# Conduzir a ANOVA com teste de Tukey
library(ExpDes)
rbd(      # função Blocos Ao Acaso
  trat,   # fator tratamentos
  bloco,  # fator blocos
  y,      # variável respostas
  quali = TRUE, # fator qualitativo
  sigF = 0.05,  # signif. teste F
  sigT = 0.05,  # signif. teste de médias
  mcomp = "tukey" # o teste de Médias
)










