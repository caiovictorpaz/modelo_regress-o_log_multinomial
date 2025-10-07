# Regressão log_multinomial
Modelo de Regressão Logística Multinomial desenvolvido para o PPG Ecologia UFV

# Modelagem de Nicho de Besouros Ciídeos 

Status: Em Andamento
Método: Regressão Logística Multinomial

# 1. Visão Geral do Projeto

Este projeto de doutorado aplica a Regressão Logística Multinomial para modelar o nicho ecológico de espécies de besouros (Coleoptera) associadas a fungos Basidiomicetos.

O objetivo é analisar como variáveis de substrato e ambientais predizem a probabilidade de ocorrência de cada espécie em diferentes categorias de uso de fungos. Buscamos quantificar a segregação de nicho e as preferências de substrato que estruturam as comunidades desses insetos.

# 2. Requisitos de Software

Para rodar as análises, você precisará da Linguagem R (versão ≥4.0) e os seguintes pacotes:

Pacotes R Requeridos

Instale os pacotes necessários no R:
R

#Pacotes de manipulação e análise
install.packages(c("tidyverse", "nnet", "mfx", "ggplot2", "car"))

#Carregar os pacotes
library(tidyverse)        # Manipulação de dados
library(nnet)             # Regressão Logística Multinomial (Função multinom())
library(mfx)              # Odds Ratios e Efeitos Marginais
#...

# 4. Fluxo de Análise

Siga o script em ordem para replicar o fluxo de trabalho:

    Limpeza e Preparo: Execute a primeira parte do arquivo .R.

    Modelagem Principal: Execute a segunda parte do arquivo .R.

    Avaliação e Resultados: Execute a última parte do arquivo .R para interpretar os coeficientes, calcular os Odds Ratios e gerar os gráficos finais de nicho.

# 5. Contato e Citação

Citação

Se utilizar este código em seu trabalho, cite o repositório e o autor (em construção):

    [Caio Victor da Paz e Figueiredo]. (2025). Modelagem de Nicho de Besouros Ciídeos. Repositório GitHub. Disponível em: [https://github.com/caiovictorpaz]

Contato

    Autor: [Caio Victor da Paz e Figueiredo]

    Email: [caiovictor.paz@gmail.com]

# 6. Licença

Este projeto é livre para uso.    
