library(ggplot2)
library(qcc)

# Carregar os dados
dados <- read.csv("dados_pareto_final.csv")

# Criar o gráfico de Pareto
png("grafico_pareto_R.png", width = 1200, height = 700)
pareto.chart(dados$Ocorrências, names = dados$Defeito, main = "Gráfico de Pareto de Defeitos (R)", ylab = "Frequência", xlab = "Defeito")
dev.off()

cat("Gráfico de Pareto gerado com sucesso em 'grafico_pareto_R.png'\n")

