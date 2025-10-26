#############################################################
# Script: Testes Paramétricos no R com dados de solo e clima
# Arquivo: dados_parametricos.xlsx
# Autor: [Seu nome ou canal]
# Descrição: Verificação de pressupostos, testes t, ANOVA e correlação
# Data: [Atualizar se desejar]
#############################################################

#------------------------------------------------------------
# 1. Instalar e carregar pacotes
#------------------------------------------------------------
#install.packages(c("readxl", "tidyverse", "janitor", "car", "ggpubr"))

library(readxl)
library(tidyverse)
library(janitor)
library(car)
library(ggpubr)

#------------------------------------------------------------
# 2. Ler e preparar os dados
#------------------------------------------------------------
dados <- read_excel("dados_parametricos.xlsx") %>%
  clean_names()

# Visualizar estrutura
glimpse(dados)

# Estatísticas descritivas
summary(dados)

#------------------------------------------------------------
# 3. Exploração inicial dos dados
#------------------------------------------------------------
# Histograma da Fertilidade do Solo
ggplot(dados, aes(x = fertilidadesolo)) +
  geom_histogram(bins = 20, fill = "skyblue", color = "black") +
  labs(title = "Distribuição da Fertilidade do Solo",
       x = "Fertilidade do Solo", y = "Frequência") +
  theme_minimal()

#------------------------------------------------------------
# 4. Verificação de pressupostos
#------------------------------------------------------------

# Normalidade - Shapiro-Wilk
shapiro.test(dados$fertilidadesolo)

# → Interpretação:
# O teste de Shapiro-Wilk avalia se os dados seguem distribuição normal.
# - H0 (hipótese nula): os dados são normais.
# - H1 (hipótese alternativa): os dados não são normais.
# Interpretação prática:
# - p > 0.05 → Não rejeitamos H0 → os dados são aproximadamente normais.
# - p < 0.05 → Rejeitamos H0 → os dados não são normais (considerar teste não-paramétrico ou transformação).

#------------------------------------------------------------

# Homogeneidade das variâncias - Levene Test
# Homogeneidade das variâncias - Levene Test
# Teste
dados$local <- as.factor(dados$local)
leveneTest(fertilidadesolo ~ local, data = dados)



# → Interpretação:
# O teste de Levene verifica se os grupos possuem variâncias iguais.
# - H0: as variâncias são iguais entre os grupos.
# - H1: as variâncias são diferentes.
# Interpretação prática:
# - p > 0.05 → pressuposto atendido → variâncias homogêneas.
# - p < 0.05 → variâncias diferentes → pressuposto violado.
# (Se violado, pode-se usar o t-test com var.equal = FALSE ou ANOVA de Welch.)

#------------------------------------------------------------
# 5. Testes Paramétricos
#------------------------------------------------------------

# 5.1 Teste t de Student (exemplo: Fazenda A vs Fazenda B)
#------------------------------------------------------------
# Teste automático: t-test (2 grupos) ou ANOVA (3+ grupos)
#------------------------------------------------------------

# Contar quantos grupos existem
n_grupos <- length(unique(dados$local))

cat("Número de grupos encontrados:", n_grupos, "\n\n")

if (n_grupos == 2) {
  #------------------------------------------------------------
  # Caso 1: Apenas 2 grupos → Teste t de Student
  #------------------------------------------------------------
  cat("Executando Teste t de Student (2 grupos)...\n\n")
  
  resultado_t <- t.test(fertilidadesolo ~ local, data = dados, var.equal = TRUE)
  print(resultado_t)
  
  # Interpretação automática
  if (resultado_t$p.value < 0.05) {
    cat("\n→ Resultado: Diferença significativa entre as médias (p < 0.05).")
  } else {
    cat("\n→ Resultado: Não há diferença significativa entre as médias (p ≥ 0.05).")
  }
  
} else if (n_grupos > 2) {
  #------------------------------------------------------------
  # Caso 2: 3 ou mais grupos → ANOVA + Tukey
  #------------------------------------------------------------
  cat("Executando ANOVA (3 ou mais grupos)...\n\n")
  
  anova_result <- aov(fertilidadesolo ~ local, data = dados)
  summary(anova_result)
  
  p_val <- summary(anova_result)[[1]][["Pr(>F)"]][1]
  
  if (p_val < 0.05) {
    cat("\n→ Resultado: Há diferença significativa entre pelo menos um par de médias (p < 0.05).")
    cat("\nExecutando teste post-hoc de Tukey...\n\n")
    tukey <- TukeyHSD(anova_result)
    print(tukey)
  } else {
    cat("\n→ Resultado: Não há diferença significativa entre os grupos (p ≥ 0.05).")
  }
  
} else {
  cat("⚠️ É necessário pelo menos 2 grupos para realizar o teste.")
}


# → Interpretação:
# O teste t compara as médias de dois grupos (ex: Fazenda A vs B).
# - H0: as médias são iguais.
# - H1: as médias são diferentes.
# Interpretação prática:
# - p < 0.05 → diferença significativa entre as médias → efeito real.
# - p > 0.05 → sem diferença significativa → médias semelhantes.
# Atenção: o argumento var.equal = TRUE assume variâncias iguais (verificar Levene antes).

#------------------------------------------------------------

# 5.2 ANOVA para vários locais
anova_result <- aov(fertilidadesolo ~ local, data = dados)
summary(anova_result)

# → Interpretação:
# A ANOVA testa se há diferença entre as médias de 3 ou mais grupos.
# - H0: todas as médias são iguais.
# - H1: pelo menos uma média é diferente.
# Interpretação prática:
# - p < 0.05 → pelo menos um grupo difere → seguir com teste post-hoc (Tukey).
# - p > 0.05 → sem diferença significativa entre os locais.

# Teste post-hoc de Tukey
TukeyHSD(anova_result)

# → Interpretação:
# O teste de Tukey compara todos os pares de grupos após ANOVA.
# - Mostra diferenças entre pares e respectivos p-valores ajustados.
# Interpretação prática:
# - p < 0.05 → diferença significativa entre esses dois locais.
# - p > 0.05 → sem diferença significativa.
# O intervalo de confiança (conf.lwr / conf.upr) indica a magnitude e direção da diferença.

#------------------------------------------------------------

# 5.3 Correlação entre Chuva e Fertilidade
cor.test(dados$chuva_mm, dados$fertilidadesolo, method = "pearson")

# → Interpretação:
# Avalia a relação linear entre chuva e fertilidade do solo.
# - r = coeficiente de correlação (entre -1 e 1)
#     r > 0 → correlação positiva (à medida que a chuva aumenta, fertilidade tende a aumentar)
#     r < 0 → correlação negativa (chuva maior, fertilidade menor)
#     |r| próximo de 1 → forte correlação
#     |r| próximo de 0 → correlação fraca
# - p < 0.05 → correlação significativa (estatisticamente diferente de zero)
# - p > 0.05 → correlação não significativa


#------------------------------------------------------------
# 6. Visualização dos resultados
#------------------------------------------------------------

# Boxplot por Local
ggboxplot(dados, x = "local", y = "fertilidadesolo", fill = "local", palette = "npg") +
  labs(title = "Distribuição da Fertilidade do Solo por Local",
       x = "Local", y = "Fertilidade do Solo") +
  theme_minimal()

# Gráfico de Correlação entre Chuva e Fertilidade
ggplot(dados, aes(x = chuva_mm, y = fertilidadesolo)) +
  geom_point(aes(color = temperatura_c), size = 2, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  labs(title = "Correlação entre Chuva e Fertilidade do Solo",
       x = "Chuva (mm)", y = "Fertilidade do Solo") +
  theme_minimal()

#------------------------------------------------------------
# Fim do script
#############################################################

