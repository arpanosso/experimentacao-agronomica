# Data 07/12/2026
# Programado Por Alan Rodrigo Panosso
# Rotina para Várias Variáveis

# Carregando Pacotes
library(tidyverse)
library(readxl)
library(janitor)
library(lawstat)
library(nortest)

# Entada de dados
data_set_daninhas <- read_xlsx("data/daninhas.xlsx") |>
  clean_names()

# Resumo do banco de Dados
glimpse(data_set_daninhas)

## VAMOS MIGRAR PARA O RMARKDOWN
