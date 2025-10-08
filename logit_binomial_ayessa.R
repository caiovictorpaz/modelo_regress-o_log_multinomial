library(dplyr)
library(lme4)
library(DHARMa)
library(ggplot2)
library(patchwork) # Para combinar gráficos ggplot
library(GGally)    # Para ggpairs (matriz de correlação)


dados_analise<- read.table("besouro_fungos1.txt", h=T,stringsAsFactors = T)

cat("--- DADOS CARREGADOS ---\n")
cat("Dimensões dos dados:\n")
print(dim(dados_analise))
cat("\nPrimeiras linhas dos dados:\n")
print(head(dados_analise))
cat("\nEstrutura (tipos de dados iniciais):\n")
print(str(dados_analise))

# --- 2. Verificações Cruciais Pré-Modelagem e Ajustes ---

cat("\n\n--- INICIANDO VERIFICAÇÕES PRÉ-MODELAGEM ---\n")

# 2.1 Tipos de Dados
cat("\nVerificando e ajustando tipos de dados...\n")
if (!is.factor(dados_analise$especie_Ciidae)) {
  dados_analise$especie_Ciidae <- as.factor(dados_analise$especie_Ciidae)
  cat("'especie_Ciidae' convertida para fator.\n")
}
preditores_continuos <- c("gs", "gc", "pp") # "soma_medidas" REMOVIDA
for (pred in preditores_continuos) {
  if (!is.numeric(dados_analise[[pred]])) {
    cat(paste0("Atenção: Preditor '", pred, "' não é numérico. Verifique seus dados.\n"))
  }
}
nomes_colunas_fungos <- paste0("Usa_Fungo_", 1:4)
for (resp in nomes_colunas_fungos) {
  if (!resp %in% names(dados_analise)) {
    cat(paste0("AVISO: Coluna de resposta '", resp, "' não encontrada! Adicionando como zeros para o script rodar.\n"))
    dados_analise[[resp]] <- 0 # Adicionar coluna com zeros se ausente
  }
  if (!all(na.omit(dados_analise[[resp]]) %in% c(0, 1))) {
    cat(paste0("Atenção: Variável resposta '", resp, "' contém valores diferentes de 0 ou 1 (ignorando NAs). Verifique.\n"))
  }
}
cat("\nEstrutura (tipos de dados após ajustes potenciais):\n")
print(str(dados_analise))

# 2.2 Valores Ausentes (NAs)
cat("\nVerificando valores ausentes (NAs)...\n")
print(colSums(is.na(dados_analise)))
cat("Lembre-se: 'glmer' geralmente remove linhas com NAs (listwise deletion).\n")

# 2.3 Outliers nos Preditores Contínuos
cat("\nResumo estatístico dos preditores contínuos (para ajudar a identificar outliers):\n")
print(summary(dados_analise[, preditores_continuos]))

# 2.4 Multicolinearidade entre Preditores Contínuos
cat("\nVerifique a multicolinearidade (veja gráfico ggpairs na EDA).\n")

# 2.5 Escalonamento (Scaling) dos Preditores Contínuos (Opcional)
#escalonar_preditores <- FALSE
#if (escalonar_preditores) {
#  cat("\nEscalonando preditores contínuos...\n")
#  dados_analise[preditores_continuos] <- lapply(dados_analise[preditores_continuos], #scale)
#}

#dados_analise$gs <- as.vector(dados_analise$gs) 
#dados_analise$gc <- as.vector(dados_analise$gs) 
#dados_analise$pp <- as.vector(dados_analise$gs) 

# 2.6 Variação Suficiente nas Variáveis
cat("\nVerificando variação nas variáveis resposta...\n")
for (resp in nomes_colunas_fungos) {
  if (resp %in% names(dados_analise)) {
    cat(paste0("Tabela para ", resp, ":\n")); print(table(dados_analise[[resp]], useNA = "ifany"))
    if (length(unique(na.omit(dados_analise[[resp]]))) < 2) {
      cat(paste0("ATENÇÃO: '", resp, "' não tem variação suficiente.\n"))
    }
  }
}
cat("\nVerificando número de observações por 'especie_Ciidae'...\n")
print(table(dados_analise$especie_Ciidae))


# --- 3. Gráficos Exploratórios (EDA) com ggplot2 ---
cat("\n\n--- INICIANDO ANÁLISE EXPLORATÓRIA DE DADOS (EDA) ---\n")
theme_set(theme_minimal(base_size = 11))

p_dist_gs <- ggplot(dados_analise, aes(x = gs)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15, fill = "skyblue", color = "black", alpha = 0.7) + # Usando after_stat(density)
  geom_density(alpha = 0.5, fill = "steelblue") +
  labs(title = "Distribuição de 'gs'", x = "gs", y = "Densidade")
print(p_dist_gs)

if ("Usa_Fungo_1" %in% names(dados_analise) && "gs" %in% names(dados_analise)) {
  p_gs_vs_fungo1 <- ggplot(dados_analise, aes(x = factor(Usa_Fungo_1), y = gs, fill = factor(Usa_Fungo_1))) +
    geom_boxplot(alpha = 0.7, na.rm=TRUE) +
    geom_jitter(width = 0.1, alpha = 0.3, height = 0, na.rm=TRUE) +
    scale_fill_manual(values = c("0" = "coral", "1" = "lightgreen")) +
    labs(title = "Uso de Fungo 1 vs. 'gs'", x = "Usa Fungo 1", y = "gs") +
    theme(legend.position = "none")
  print(p_gs_vs_fungo1)
}

cat("\nGerando matriz de correlação (GGally::ggpairs)...\n")
if (length(preditores_continuos) > 0 && all(preditores_continuos %in% names(dados_analise))) {
  dados_para_ggpairs <- dados_analise[, preditores_continuos, drop = FALSE] # drop=FALSE para manter como dataframe se houver 1 preditor
  dados_para_ggpairs <- dados_para_ggpairs[complete.cases(dados_para_ggpairs),]
  if(nrow(dados_para_ggpairs) > 1 && ncol(dados_para_ggpairs) > 0) {
    grafico_correlacao_preditores <- GGally::ggpairs(dados_para_ggpairs, title = "Matriz de Correlação entre Preditores")
    print(grafico_correlacao_preditores)
  } else { cat("Dados insuficientes para ggpairs após remover NAs ou nenhum preditor selecionado.\n") }
} else { cat("Preditores contínuos não encontrados para ggpairs.\n") }


# --- 4. Ajuste dos Modelos GLMM ---
cat("\n\n--- AJUSTANDO MODELOS GLMM ---\n")
lista_modelos <- list()

# ATENÇÃO: "soma_medidas" FOI REMOVIDA DA FÓRMULA
formula_base_str <- paste0("~ ", paste(preditores_continuos, collapse = " + "), " + (1 | especie_Ciidae)")

for (nome_resp_atual in nomes_colunas_fungos) {
  if (!nome_resp_atual %in% names(dados_analise) || length(unique(na.omit(dados_analise[[nome_resp_atual]]))) < 2) {
    cat(paste0("\nPulando modelo para '", nome_resp_atual, "' devido a ausência ou falta de variação.\n"))
    next
  }
  
  cat(paste0("\n--- Ajustando modelo para: ", nome_resp_atual, " ---\n"))
  formula_atual_str <- paste0(nome_resp_atual, " ", formula_base_str)
  formula_atual <- as.formula(formula_atual_str)
  
  tryCatch({
    modelo <- glmer(formula_atual,
                    data = dados_analise,
                    family = binomial(link = "logit"),
                    control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
    lista_modelos[[nome_resp_atual]] <- modelo
    cat(paste0("Modelo para ", nome_resp_atual, " ajustado.\n"))
    print(summary(modelo))
  }, error = function(e) {
    cat(paste0("ERRO ao ajustar modelo para ", nome_resp_atual, ": ", e$message, "\n"))
  })
}



# ###################################################################### #
# INÍCIO DA SEÇÃO DE INTERPRETAÇÃO AUTOMATIZADA                          #
# ###################################################################### #
cat(paste0("\n--- Análise de Resultados (Odds Ratio e p-valor) para: ", nome_resp_atual, " ---\n"))

# 1. Extrair coeficientes e calcular Odds Ratios
coefs <- as.data.frame(summary(modelo)$coefficients)
colnames(coefs) <- c("Estimativa", "Erro_Padrao", "Valor_z", "Valor_p")
coefs$Termo <- rownames(coefs)
coefs$Odds_Ratio <- exp(coefs$Estimativa)
coefs <- coefs[, c("Termo", "Estimativa", "Odds_Ratio", "Valor_z", "Valor_p")]

# 2. Imprimir tabela de resultados
cat("\nTabela de Coeficientes e Odds Ratios:\n")
print(format(coefs, digits = 4, scientific = FALSE))

# 3. Gerar interpretação linha a linha e coletar informações para o resumo
cat("\nInterpretação dos Efeitos Fixos:\n")

pred_sig_pos <- c()
pred_sig_neg <- c()
pred_nao_sig <- c()

# Loop através dos preditores (ignorar o Intercepto)
for (i in 2:nrow(coefs)) {
  termo_atual <- coefs$Termo[i]
  or_atual <- coefs$Odds_Ratio[i]
  p_valor_atual <- coefs$Valor_p[i]
  
  cat(paste0("- Preditor '", termo_atual, "':\n"))
  
  if (p_valor_atual < 0.05) {
    if (or_atual > 1) {
      aumento_pct <- (or_atual - 1) * 100
      cat(paste0("  > EFEITO SIGNIFICATIVO. Para cada aumento de uma unidade em '", termo_atual, 
                 "', a CHANCE (odds) de usar este fungo AUMENTA em ", round(aumento_pct, 2), "%. ",
                 "(OR = ", round(or_atual, 2), ", p = ", format(p_valor_atual, digits=3, scientific=TRUE), ")\n"))
      pred_sig_pos <- c(pred_sig_pos, termo_atual)
    } else {
      reducao_pct <- (1 - or_atual) * 100
      cat(paste0("  > EFEITO SIGNIFICATIVO. Para cada aumento de uma unidade em '", termo_atual, 
                 "', a CHANCE (odds) de usar este fungo DIMINUI em ", round(reducao_pct, 2), "%. ",
                 "(OR = ", round(or_atual, 2), ", p = ", format(p_valor_atual, digits=3, scientific=TRUE), ")\n"))
      pred_sig_neg <- c(pred_sig_neg, termo_atual)
    }
  } else {
    cat(paste0("  > Efeito NÃO estatisticamente significativo. ",
               "(p = ", round(p_valor_atual, 3), ")\n"))
    pred_nao_sig <- c(pred_nao_sig, termo_atual)
  }
}

# ###################################################################### #
# INÍCIO DA SEÇÃO DE RESUMO DO MODELO (NOVO CÓDIGO)                       #
# ###################################################################### #





# --- 5. Diagnóstico dos Modelos com DHARMa ---
cat("\n\n--- DIAGNÓSTICO DOS MODELOS COM DHARMA ---\n")
for (nome_modelo in names(lista_modelos)) {
  modelo_atual <- lista_modelos[[nome_modelo]]
  
  if (!is.null(modelo_atual)) {
    cat(paste0("\n\n--- Diagnóstico DHARMa para: ", nome_modelo, " ---\n"))
    
    simulationOutput <- NULL
    tryCatch({
      simulationOutput <- simulateResiduals(fittedModel = modelo_atual, n = 250, plot = FALSE)
    }, error = function(e) {
      cat(paste0("ERRO ao simular resíduos DHARMa para ", nome_modelo, ": ", e$message, "\n"))
    })
    
    if(!is.null(simulationOutput)){
      # 5.1 Gerar todos os gráficos de diagnóstico padrão do DHARMa (inclui Q-Q plot)
      cat("\nGerando gráficos de diagnóstico DHARMa padrão...\n")
      png_filename <- paste0("DHARMa_plots_", gsub("[^A-Za-z0-9_]", "_", nome_modelo), ".png")
      png(filename = png_filename, width = 800, height = 800) # Ajuste tamanho se necessário
      plot(simulationOutput, main = paste("Diagnósticos DHARMa para", nome_modelo))
      dev.off()
      cat(paste0("Gráficos DHARMa para ", nome_modelo, " salvos como '",png_filename,"'.\n"))
      cat("O gráfico Q-Q (Quantile-Quantile) é o primeiro plot à esquerda na imagem gerada.\n")
      
      # 5.2 Teste de Uniformidade (base para o Q-Q plot)
      cat("\n--- Teste de Uniformidade dos Resíduos (KS-test) ---\n")
      # O teste de Kolmogorov-Smirnov é usado para verificar se os resíduos seguem uma distribuição uniforme.
      # Um p-valor baixo (< 0.05) indica desvio da uniformidade (problema).
      uniformity_test <- testUniformity(simulationOutput)
      print(uniformity_test)
      
      # 5.3 Teste de Dispersão
      cat("\n--- Teste de Dispersão ---\n")
      # Verifica se há subdispersão ou superdispersão.
      # Um p-valor baixo (< 0.05) indica que a dispersão observada é significativamente diferente da esperada.
      dispersion_test <- testDispersion(simulationOutput)
      print(dispersion_test)
      
      # 5.4 Teste de Outliers (opcional, mas útil)
      cat("\n--- Teste de Outliers ---\n")
      outlier_test <- testOutliers(simulationOutput, type = "binomial") # 'binomial' é comum para resíduos entre 0 e 1
      print(outlier_test)
      
    }
  } else {
    cat(paste0("\nModelo para ", nome_modelo, " não foi ajustado ou falhou, pulando diagnóstico DHARMa.\n"))
  }
}

# --- 6. Gráfico Único com Probabilidades Previstas (ggplot2) ---
cat("\n\n--- GERANDO GRÁFICO DE PROBABILIDADES PREVISTAS ---\n")
# ATENÇÃO: "soma_medidas" FOI REMOVIDA DA PREDIÇÃO

mean_gc <- mean(dados_analise$gc, na.rm = TRUE)
mean_pp <- mean(dados_analise$pp, na.rm = TRUE)
# mean_soma_medidas FOI REMOVIDO

gs_range <- seq(min(dados_analise$gs, na.rm = TRUE), max(dados_analise$gs, na.rm = TRUE), length.out = 100)
df_predicao_base <- data.frame(
  gs = gs_range,
  gc = mean_gc,
  pp = mean_pp
  # soma_medidas = mean_soma_medidas FOI REMOVIDO
)

df_prob_preditas_total <- data.frame()

if (length(lista_modelos) > 0) {
  for (nome_modelo in names(lista_modelos)) {
    modelo_atual <- lista_modelos[[nome_modelo]]
    
    if (!is.null(modelo_atual)) {
      df_predicao_atual <- df_predicao_base
      if (length(levels(dados_analise$especie_Ciidae)) > 0) {
        df_predicao_atual$especie_Ciidae <- factor(sample(levels(dados_analise$especie_Ciidae), 1),
                                                   levels = levels(dados_analise$especie_Ciidae))
      } else { # Fallback se especie_Ciidae não tiver níveis (improvável se fator)
        df_predicao_atual$especie_Ciidae <- NA
      }
      
      prob_preditas <- NULL
      tryCatch({
        prob_preditas <- predict(modelo_atual, newdata = df_predicao_atual, type = "response", re.form = NA)
      }, error = function(e){
        cat(paste0("Erro ao predizer para modelo ", nome_modelo, ": ", e$message, "\n"))
      })
      
      if(!is.null(prob_preditas)){
        df_temp <- data.frame(
          gs = gs_range,
          Probabilidade_Predita = prob_preditas,
          Grupo_Fungo = gsub("Usa_", "", nome_modelo)
        )
        df_prob_preditas_total <- bind_rows(df_prob_preditas_total, df_temp)
      }
    }
  }
}

if (nrow(df_prob_preditas_total) > 0) {
  grafico_prob_combinado <- ggplot(df_prob_preditas_total, aes(x = gs, y = Probabilidade_Predita, color = Grupo_Fungo)) +
    geom_line(linewidth = 1) +
    labs(title = "Probabilidade Predita de Uso dos Grupos de Fungos vs. 'gs'",
         subtitle = "Outros preditores na média; nível populacional",
         x = "Medida 'gs' da Genitália",
         y = "Probabilidade Predita de Uso",
         color = "Grupo de Fungo") +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0,1)) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top",
          plot.title = element_text(hjust = 0.5),
          plot.subtitle = element_text(hjust = 0.5))
  
  print(grafico_prob_combinado)
  ggsave("probabilidades_preditas_combinado_sem_soma.png", plot = grafico_prob_combinado, width = 8, height = 6)
  cat("\nGráfico combinado de probabilidades preditas gerado e salvo como 'probabilidades_preditas_combinado_sem_soma.png'.\n")
  
} else {
  cat("\nNenhuma probabilidade predita foi gerada para o gráfico combinado.\n")
}

cat("\n\n--- ANÁLISE CONCLUÍDA ---\n")




















# --- 6. Gráfico Único com Probabilidades Previstas (ggplot2) ---
cat("\n\n--- GERANDO GRÁFICO DE PROBABILIDADES PREVISTAS (COM IC e LEGENDA AJUSTADA) ---\n")

mean_gc <- mean(dados_analise$gc, na.rm = TRUE)
mean_pp <- mean(dados_analise$pp, na.rm = TRUE)

gs_min <- min(dados_analise$gs, na.rm = TRUE)
gs_max <- max(dados_analise$gs, na.rm = TRUE)
gs_range <- if (is.finite(gs_min) && is.finite(gs_max) && gs_min < gs_max) {
  seq(gs_min, gs_max, length.out = 100)
} else if (is.finite(gs_min)) {
  seq(gs_min - 1, gs_min + 1, length.out = 100) # Fallback
} else {
  seq(0,1, length.out=100) # Ultimate fallback
}


df_predicao_base <- data.frame(
  gs = gs_range,
  gc = mean_gc,
  pp = mean_pp
)

df_prob_preditas_total <- data.frame()

if (length(lista_modelos) > 0) {
  for (nome_modelo in names(lista_modelos)) {
    modelo_atual <- lista_modelos[[nome_modelo]]
    
    if (!is.null(modelo_atual)) {
      df_predicao_atual <- df_predicao_base
      if (length(levels(dados_analise$especie_Ciidae)) > 0) {
        df_predicao_atual$especie_Ciidae <- factor(sample(levels(dados_analise$especie_Ciidae), 1),
                                                   levels = levels(dados_analise$especie_Ciidae))
      } else { 
        df_predicao_atual$especie_Ciidae <- NA 
      }
      
      fit_prob <- NA; lower_ci <- NA; upper_ci <- NA # Inicializar
      tryCatch({
        # Predizer na escala do link para obter SEs mais robustos para o IC
        pred_list <- predict(modelo_atual, newdata = df_predicao_atual, type = "link", se.fit = TRUE, re.form = NA)
        
        fit_prob <- plogis(pred_list$fit)
        ci_half_width <- 1.96 * pred_list$se.fit # Para IC 95%
        lower_ci <- plogis(pred_list$fit - ci_half_width)
        upper_ci <- plogis(pred_list$fit + ci_half_width)
        
      }, error = function(e){
        cat(paste0("Erro ao predizer com SE para modelo ", nome_modelo, ": ", e$message, "\n"))
      })
      
      if(!all(is.na(fit_prob))){ # Checar se a predição foi bem sucedida
        # Modificar o nome do grupo para a legenda
        grupo_legenda <- gsub("Usa_Fungo_", "Grupo ", nome_modelo)
        
        df_temp <- data.frame(
          gs = gs_range,
          Probabilidade_Predita = fit_prob,
          Lower_CI = lower_ci,
          Upper_CI = upper_ci,
          Grupo_Fungo = grupo_legenda # Usar o nome modificado
        )
        df_prob_preditas_total <- bind_rows(df_prob_preditas_total, df_temp)
      }
    }
  }
}

if (nrow(df_prob_preditas_total) > 0) {
  # Assegurar que Grupo_Fungo seja fator para ordem correta na legenda, se necessário
  df_prob_preditas_total$Grupo_Fungo <- factor(df_prob_preditas_total$Grupo_Fungo, 
                                               levels = paste0("Grupo ", 1:4))
  
  grafico_prob_combinado <- ggplot(df_prob_preditas_total, aes(x = gs, y = Probabilidade_Predita, color = Grupo_Fungo, fill = Grupo_Fungo)) +
    geom_line(linewidth = 1) +
    geom_ribbon(aes(ymin = Lower_CI, ymax = Upper_CI), alpha = 0.2, linetype = "dashed", show.legend = FALSE) + # linetype opcional para borda da fita
    labs(title = "Probabilidade Predita de Uso dos Grupos de Fungos vs. 'gs'",
         # Subtítulo removido
         x = "Medida 'gs' da Genitália",
         y = "Probabilidade Predita de Uso",
         color = "Grupo de Fungo", # Título da legenda de cor
         fill = "Grupo de Fungo") +  # Título da legenda de preenchimento (para geom_ribbon se show.legend=TRUE)
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0,1)) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "right", # Legenda à direita
      plot.title = element_text(hjust = 0.5)
      # plot.subtitle = element_text(hjust = 0.5) # Linha do subtítulo removida
    )
  
  print(grafico_prob_combinado)
  ggsave("probabilidades_preditas_ajustado.png", plot = grafico_prob_combinado, width = 10, height = 6) # Ajustar tamanho se necessário
  cat("\nGráfico combinado de probabilidades preditas (ajustado) gerado e salvo como 'probabilidades_preditas_ajustado.png'.\n")
  
} else {
  cat("\nNenhuma probabilidade predita foi gerada para o gráfico combinado.\n")
}

cat("\n\n--- ANÁLISE CONCLUÍDA ---\n")

