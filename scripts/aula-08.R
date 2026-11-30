# Data 30/11/2026
# Programado Por Alan Rodrigo Panosso
# Delineamento Inteiramente Casualizados

# Carregando Pacotes
library(tidyverse)
library(readxl)
library(janitor)

# Ler o conjunto de dados
data_set_prod <- read_xlsx("data/dados-dic.xlsx",
                             sheet = "prod") |>
  clean_names()

# Visualização
## resumo do Banco de dados
glimpse(data_set_prod)

# Visualização com o {skimr}
library(skimr)
skim(data_set_prod)

# Estatísticas Descritivas
# N
# Média
# Variancia
# Desv Pad
# Mediana
# Max
# Min
# CV
data_set_prod |>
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
data_set_prod |>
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
data_set_prod |>
  ggplot(aes(x=y)) +
  geom_histogram(
    color="black",
    fill="lightgrey",
    bins = 7 # controla o número de retângulos
  ) +
  theme_bw()

# Boxplot
data_set_prod |>
  ggplot(aes(x=trat, y=y, fill=as_factor(trat)))+
  geom_boxplot() +
  geom_jitter(color = "red")+
  theme_bw()

# Criar o Modelo da ANOVA
## isolar y e trat
{
  y <- data_set_prod$y
  trat <- as_factor(data_set_prod$trat)

  ## Criando o modelo da ANOVA
  mod_prod <- aov(yt ~ trat)
}

## Visualizar o quadro da ANOVA
anova(mod_prod)

# Diagnósticos (testes da Pressuposições)
## Normalidade dos erros
### isolar os erros - studentizados
rs <- rstudent(mod_prod)

## Criar o hitograma dos resíduos
hist(rs)

## testes de Normalidade
### Ho: Dados seguem a Distribuição Normal
### H1: Dados não seguem a Distribuição Normal
shapiro.test(rs)
# p-value > 0.05 [0.01], não rejeitamos Ho e
# concluímos que os resíduos seguem a
# distribuição normal.
boxplot(rs ~trat)

# Resíduos vs Preditos (outliers)
yp <- predict(mod_prod)
plot(yp, rs,"p", ylim=c(-5,5))
abline(h=c(-3.5, 3.5), col="red")

## Demais teste de Normalidade
library(nortest)
lillie.test(rs)
ad.test(rs)
cvm.test(rs)

## Homocedasticidade (homegeneidade de variâncias)
library(lawstat)
# testes de normalidade
## H0: As variâncias são Homogêneas (homocedasticidade)
## H1: As variâncias Não são homogêneas (heterocedasticidade)
levene.test(yt, trat, location = "mean")
## Se p-value < 0.05 - rejeitamos h0
# Concluímos ao nível de 5% de significância
# que as variâncias são iguais (homocedásticas)

levene.test(yt, trat, location = "median")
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
data_set_prod |>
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
              data = data_set_prod |>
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
yt <- y^(1-b/2)

# Homogeneidade das Variâncias (Transformações - Box-Cox)
# A tranformação Box-Cox é uma das possíveis formas de
# contornar o problema de dados
# que não obedecem os pressupostos da análise de variância,
# como normalidade dos dados.
require(MASS)
boxcox(mod_prod,seq(-2,2,0.2))

# se lambda não difere de 1 = Homocedástico
# se lambda difere de 1 = Transformacao:
### Yt=Y^lambda    se lambda difere de 0
### Yt=log(Y) se lambda não difere de 0
# como lambda não diferiu de zero (0) utilizaremos
# a transformação logarítmica
yt <- log(y)

box_cox <- boxcox(mod_prod)
tibble(
  lambda = box_cox$x,
  log_likelihood = box_cox$y
) |> arrange(desc(log_likelihood))

# Conduzir a ANOVA com teste de Tukey
library(ExpDes)
trat <- as_factor(data_set_prod$trat)
yt <- (data_set_prod$y)^(1-b/2)
crd(trat, yt,
    quali = TRUE,
    mcomp = "tukey",
    sigF = 0.05,
    sigT = 0.05)

data_set_prod |>
  group_by(trat) |>
  summarise(
    media = mean(y, na.rm=TRUE)
  )

