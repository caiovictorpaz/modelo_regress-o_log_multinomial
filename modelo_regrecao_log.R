################################################################################
################################################################################
## INSTALANDO E CHAMANDO OS PACOTES NECESSÁRIOS


library(nnet)
library(ggeffects)
library(ggplot2)
library(dplyr)
library(tidyr)
#library(VGAM)
library(glmmTMB)




################################################################################
## carregando a planilha

dados <-read.table("Medidas_O.txt", h = T , stringsAsFactors = T)

# 1. CRIAR DADOS DE EXEMPLO
# --------------------------------------------------------------------------

dados$especie_c <- as.factor(dados$especie_Ciidae)
# Exemplo de definição de nível de referência (se ainda não fez ou para confirmar):
dados$grupo_fungo <- relevel(dados$grupo_fungo, ref = "tres")
dados$especie_c <- relevel(dados$especie_c, ref = "Cis_occamy")
# É crucial escolher uma espécie de referência que faça sentido para sua análise.




# Isso deve listar "multinomial" entre as famílias suportadas internamente:
names(glmmTMB:::tmb_families)





modelo_multinom_glmmTMB <- glmmTMB(grupo_fungo ~ gs + gc + pp + (1 | especie_c),
                                   data = dados_final_modelo,
                                   family = "multinomial")












 

