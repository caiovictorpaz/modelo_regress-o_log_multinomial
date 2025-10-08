dados <-read.table("medidas_pca.txt", h = T , stringsAsFactors = T)

# Carregue os pacotes
library(tidyverse)
library(FactoMineR) # Para a função PCA
library(factoextra) # Para visualização de PCA
library(fastDummies) # Para one-hot encoding
install.packages("fastDummies")

# Visualize as primeiras linhas dos dados
print(head(dados))

# Aplica a codificação one-hot para 'grupo_fungo' e 'especie_Ciidae'
dados_pca <- dummy_cols(dados,
                        select_columns = c("grupo_fungo", "especie_Ciidae"),
                        remove_first_dummy = TRUE) # remove_first_dummy evita multicolinearidade

print(head(dados_pca))
# Seleciona apenas as variáveis numéricas para a PCA (incluindo as dummies e a contínua)
# Certifique-se de excluir o 'id' e as variáveis categóricas originais
dados_pca_numerico <- dados_pca %>%
  select(-grupo_fungo, -especie_Ciidae)

# Verifique as dimensões e as primeiras linhas dos dados prontos para PCA
print(dim(dados_pca_numerico))
print(head(dados_pca_numerico))

# Realiza a PCA
# scale.unit = TRUE é importante para padronizar as variáveis (média 0, desvio padrão 1)
# antes da PCA, o que é crucial quando se tem variáveis com escalas diferentes.
res.pca <- PCA(dados_pca_numerico, graph = FALSE, scale.unit = TRUE)

# --- Análise da PCA ---

# Sumário dos resultados da PCA
print(res.pca)

# Valores próprios (eigenvalues) / Variância explicada por componente
# Isso nos diz quanta informação cada componente principal retém.
print(get_eigenvalue(res.pca))

# Variáveis ativas e suas contribuições para os componentes
# Ajuda a entender quais variáveis são mais importantes para cada PC.
print(get_pca_var(res.pca))

# Coordenadas das variáveis nos componentes principais
# Essas coordenadas indicam a correlação entre a variável e o componente.
print(get_pca_var(res.pca)$coord)

# Contribuição das variáveis para a formação dos componentes
print(get_pca_var(res.pca)$contrib)

# Qualidade de representação das variáveis (cos2)
# Indica o quão bem a variabilidade de uma variável é explicada por um PC.
print(get_pca_var(res.pca)$cos2)

# Coordenadas das observações nos componentes principais
print(get_pca_ind(res.pca))

# Gráfico de Scree Plot (Cotovelo)
fviz_eig(res.pca, addlabels = TRUE, ylim = c(0, 50)) +
  labs(title = "Scree Plot da PCA",
       x = "Componentes Principais",
       y = "% de Variância Explicada") +
  theme_minimal()

# Biplot da PCA (Variáveis e Indivíduos)
# O argumento `col.ind` permite colorir os indivíduos por uma variável categórica original
# Para isso, precisamos adicionar a variável 'grupo_fungo' de volta ao objeto de resultados da PCA
# ou garantir que os índices correspondam.

# Criando um dataframe com as coordenadas dos indivíduos e a variável 'grupo_fungo'
ind_coords <- as.data.frame(get_pca_ind(res.pca)$coord)
ind_coords$grupo_fungo <- dados$grupo_fungo # Adicione a variável categórica original

a<-ggplot(ind_coords, aes(x = Dim.1, y = Dim.2, color = grupo_fungo, fill = grupo_fungo)) +
  geom_point(shape = 21, size = 3, stroke = 0.5) + # Pontos preenchidos
  stat_ellipse(geom = "polygon", alpha = 0.3, aes(fill = grupo_fungo), color = NA) + # Elipses transparentes
  scale_color_manual(
    values = c("um" = "#21CCDB", "dois" = "#9F20DB", "tres" = "#DB6E21", "quatro" = "#24DB20")
  ) +
  scale_fill_manual(
    values = c("um" = "#21CCDB", "dois" = "#9F20DB", "tres" = "#DB6E21", "quatro" = "#24DB20")  ) +
  labs(x = "Componente Principal 1",
       y = "Componente Principal 2",
       color = "Grupo do Fungo",
       fill = "Grupo do Fungo") +
  theme_classic() + # Tema Classic
  theme(plot.title = element_text(hjust = 0.5, size = 16), # Centraliza e ajusta o título
        legend.position = "right") # Posição da legenda

a

ggsave(filename = "grafico_PCA.png", plot = a, width = 10, height = 5, device = png, dpi = 300)



