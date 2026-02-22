
# LISTA - CONTROLE ESTATCSTICO DE QUALIDADE

# install.packages("qcc")

# Carregando a biblioteca necessC!ria
library(qcc)


# QUESTCO 1: GrC!fico de Medidas Individuais e Amplitude MC3vel. 

cat("\n--- QUESTCO 1: Teor de Ferro (Fe) ---\n")

# Dados de Teor de Ferro (Fe) das 30 amostras
fe_data <- c(0.169, 0.200, 0.192, 0.183, 0.185, 0.201, 0.175, 0.168, 0.205, 0.193, 
             0.201, 0.194, 0.158, 0.195, 0.180, 0.177, 0.206, 0.168, 0.174, 0.184, 
             0.210, 0.195, 0.180, 0.202, 0.206, 0.180, 0.207, 0.192, 0.170, 0.191)

# 1. GrC!fico de Medidas Individuais 
# O qcc usa 'xbar.one' para medidas individuais.

grafico_i <- qcc(fe_data, type = "xbar.one", 
                 title = "GrC!fico de Medidas Individuais - Teor de Fe",
                 xlab = "Amostra", ylab = "Teor de Fe")

# 2. GrC!fico de Amplitude MC3vel 
# Para a amplitude mC3vel, agrupamos as amostras consecutivas em pares de tamanho n=2

pares_fe <- cbind(fe_data[-length(fe_data)], fe_data[-1])

# O grC!fico tipo "R" baseado nos pares sucessivos cria o grC!fico de Amplitude MC3vel
grafico_mr <- qcc(pares_fe, type = "R", 
                  title = "GrC!fico de Amplitude MC3vel - Teor de Fe",
                  xlab = "Amostra (Pares MC3veis)", ylab = "Amplitude MC3vel")



# QUESTCO 2: GrC!fico p e Curva CO (Substratos CerC"micos)

cat("\n--- QUESTCO 2: Substratos CerC"micos ---\n")

# Dados: NC:mero de defeitos em 20 amostras
defeitos <- c(44, 48, 32, 50, 29, 31, 46, 52, 44, 48, 
              36, 52, 35, 41, 42, 30, 46, 38, 26, 30)

# Tamanho de cada amostra (n=100)
n_amostra <- rep(100, 20)

# 2.1 e 2.2 e 2.3 - ConstruC'C#o do GrC!fico de Controle p (calcula mC)dia e limites)

grafico_p <- qcc(defeitos, sizes = n_amostra, type = "p", 
                 title = "GrC!fico de Controle p - ProporC'C#o de Defeitos",
                 xlab = "Amostra", ylab = "ProporC'C#o de Defeitos")

# Exibindo os valores da ProporC'C#o MC)dia e Limites de Controle no console
cat("\n1. ProporC'C#o mC)dia de defeitos do processo (p-bar):", grafico_p$center)
cat("\n2. Limites de Controle:")
cat("\n   Limite Inferior (LIC):", grafico_p$limits[1 , 1])
cat("\n   Limite Superior (LSC):", grafico_p$limits[1 , 2], "\n")

# 2.4 - AnC!lise do processo

# O qcc verifica automaticamente se hC! pontos fora de controle.
# Podemos acessar isso atravC)s de grafico_p$violations

if(length(grafico_p$violations$beyond.limits) == 0) {
  cat("\n4. ConclusC#o: NC#o hC! pontos fora dos limites. O processo encontra-se sob controle estatC-stico.\n")
} else {
  cat("\n4. ConclusC#o: O processo apresenta pontos fora de controle estatC-stico.\n")
}


# 1. Definindo os parC"metros
n <- 100 
LSC_p <- 0.5469
LIC_p <- 0.2530

limite_sup_D <- floor(n * LSC_p) 
limite_inf_D <- floor(n * LIC_p) 

# 2. Dando um ZOOM no eixo X (de 0.15 a 0.65) para quebrar a ilusC#o da Normal
p_valores <- seq(0.20, 0.67, by = 0.005)

# 3. Calculando o Erro Tipo II (Beta) usando a fC3rmula do slide
beta <- pbinom(limite_sup_D, size = n, prob = p_valores) - 
  pbinom(limite_inf_D, size = n, prob = p_valores)

# 4. Plotando o GrC!fico com o zoom
plot(p_valores, beta, 
     type = "l", col = "purple", lwd = 3,
     main = "Curva CO (Binomial) - Assimetria Evidenciada",
     xlab = "FraC'C#o nC#o conforme do processo (p)",
     ylab = expression(paste(" (", beta, ")")),
     las = 1, panel.first = grid())







# ==============================================================================
# TABELA DA CURVA CO - COM AS PARCELAS DA BINOMIAL
# Baseado na fC3rmula: Beta = P(D <= 18) - P(D <= 1)
# ==============================================================================

# 1. Tamanho da amostra (n).
# ATENCCO: Estou usando n = 50 (que C) o padrC#o matemC!tico para gerar limites de 1 e 18).
# Se no exemplo dele o 'n' era diferente (como 100), basta alterar o nC:mero 50 abaixo:
n <- 50 

# 2. SequC*ncia de proporC'C5es de defeitos (p) - Vamos variar de 0.01 a 0.50 
p_valores <- seq(0.01, 0.50, by = 0.02) 

# 3. Calculando as parcelas individuais (Probabilidade Acumulada da Binomial)
prob_ate_18 <- pbinom(18, size = n, prob = p_valores) # P(D <= 18)
prob_ate_1  <- pbinom(1,  size = n, prob = p_valores) # P(D <= 1)

# 4. Calculando o Erro Tipo II (Beta)
beta <- prob_ate_18 - prob_ate_1

# 5. Montando a Tabela Final com as colunas que vocC* pediu
tabela_completa <- data.frame(
  p = p_valores,
  `P(D <= 18)` = prob_ate_18,
  `P(D <= 1)` = prob_ate_1,
  `Beta` = beta,
  check.names = FALSE # Evita que o R estrague o nome das colunas com espaC'os e sC-mbolos
)

# 6. Exibindo a tabela (Arredondando para 4 casas decimais para ficar elegante)
tabela_completa[-1] <- round(tabela_completa[-1], 4)
print(tabela_completa)

