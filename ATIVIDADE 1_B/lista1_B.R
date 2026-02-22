# ------------------------------
# Controle Estatístico de Qualidade
# Lista 1_B - Script em R
# ------------------------------

# Dados (Tabela 1 - Agosto)
agosto <- c(
  20.32,20.73,20.49,20.62,20.51,20.59,20.60,20.35,
  20.65,20.78,20.64,20.62,20.27,20.56,20.52,20.49,
  20.26,20.57,20.59,20.50,20.47,20.53,20.47,20.60,
  20.57,20.61,20.38,20.60,20.41,20.55,20.53,20.59,
  20.58,20.21,20.77,20.38,20.46,20.83,20.58,20.52
)

# Dados (Tabela 2 - Setembro)
setembro <- c(
  20.14,20.77,20.16,19.99,20.12,20.25,20.30,20.14,
  20.14,20.25,20.43,20.51,20.16,20.41,20.65,20.23,
  20.18,20.38,20.22,20.25,20.18,20.38,20.25,20.49,
  20.35,20.25,20.40,20.29,20.27,20.62,20.58,20.19,
  20.72,20.72,20.25,20.11,20.49,20.40,20.31,20.20,
  20.16,20.48,20.64,20.18,20.52,20.60,20.53,20.60,
  19.95,20.40
)

# Limites de especificação
LSL <- 20.00
USL <- 21.00

# ------------------------------
# Função para resumo estatístico
# ------------------------------
resumo <- function(x, nome) {
  n <- length(x)
  media <- mean(x)
  s <- sd(x)
  dentro <- mean(x >= LSL & x <= USL) * 100
  fora <- 100 - dentro
  minimo <- min(x)
  maximo <- max(x)
  
  data.frame(
    Amostra = nome,
    n = n,
    Media = round(media,4),
    DesvioPadrao = round(s,4),
    PercDentro = round(dentro,2),
    PercFora = round(fora,2),
    Minimo = minimo,
    Maximo = maximo
  )
}

# Resumos
res_agosto <- resumo(agosto, "Agosto")
res_setembro <- resumo(setembro, "Setembro")

resumo_tabela <- rbind(res_agosto, res_setembro)
print(resumo_tabela)

# ------------------------------
# Histogramas (frequência relativa)
# ------------------------------
hist_relativo <- function(x, titulo) {
  hist(
    x,
    probability = TRUE,   # frequência relativa
    col = "lightblue",
    border = "black",
    main = titulo,
    xlab = "Comprimento (mm)"
  )
  abline(v = c(LSL, USL), col = "red", lty = 2, lwd = 2)
}

par(mfrow=c(1,2))
hist_relativo(agosto, "Agosto")
hist_relativo(setembro, "Setembro")
par(mfrow=c(1,1))

# ------------------------------
# Questão 2: parafusos
# ------------------------------
mu <- 0.604
sigma <- 0.003
LSL2 <- 0.600 - 0.003
USL2 <- 0.600 + 0.003

z_lower <- (LSL2 - mu)/sigma
z_upper <- (USL2 - mu)/sigma

p_conforme <- pnorm(z_upper) - pnorm(z_lower)
p_defeito <- 1 - p_conforme

cat("Questão 2:\n")
cat("Distribuição: N(0.604, 0.003^2)\n")
cat("Especificações: [", LSL2, ";", USL2, "]\n")
cat("z_lower =", round(z_lower,2), "\n")
cat("z_upper =", round(z_upper,2), "\n")
cat("% conforme =", round(100*p_conforme,4), "%\n")
cat("% defeituosos =", round(100*p_defeito,4), "%\n")
