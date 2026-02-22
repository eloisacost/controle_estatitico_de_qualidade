---
title: "Controle Estatístico de Qualidade - Lista 1_B"
author: "Eloísa da Silva Costa"
date: "2025-08-22"
output:
  pdf_document: default
  html_document: default
---



## Questão 1. 

Os limites de especificação para o comprimento de uma peça são 20 e 21 mm. Uma amostra de 40 peças, tomada no mês de agosto, forneceu os valores apresentados na Tabela.Outra amostra de 50 peças, tomada no mês de setembro, forneceu os valores apresentados na Tabela abaixo. Faça um histograma para cada amostra. Trace os limites de especificação. Compare e discuta. Será necessário fazer ajuste a média ou dispersão em ambas amostras.
Obs.: Para que os histogramas possam ser comparados coloque, no eixo das ordenadas, as frequências relativas.

## 1. Dados


``` r
# Dados de Agosto
agosto <- c(
  20.32,20.73,20.49,20.62,20.51,20.59,20.60,20.35,
  20.65,20.78,20.64,20.62,20.27,20.56,20.52,20.49,
  20.26,20.57,20.59,20.50,20.47,20.53,20.47,20.60,
  20.57,20.61,20.38,20.60,20.41,20.55,20.53,20.59,
  20.58,20.21,20.77,20.38,20.46,20.83,20.58,20.52
)

# Dados de Setembro
setembro <- c(
  20.14,20.77,20.16,19.99,20.12,20.25,20.30,20.14,
  20.14,20.25,20.43,20.51,20.16,20.41,20.65,20.23,
  20.18,20.38,20.22,20.25,20.18,20.38,20.25,20.49,
  20.35,20.25,20.40,20.29,20.27,20.62,20.58,20.19,
  20.72,20.72,20.25,20.11,20.49,20.40,20.31,20.20,
  20.16,20.48,20.64,20.18,20.52,20.60,20.53,20.60,
  19.95,20.40
)

# Limites de especificação dado na questão 
LIE <- 20.00
LSE <- 21.00


range(agosto)
```

```
## [1] 20.21 20.83
```

``` r
range(setembro)
```

```
## [1] 19.95 20.77
```
Inseri os vetores com os comprimentos coletados de cada mês. Defini os limites de especificação informados no enunciado. Definindo esses limites, vou traçar as linhas no histograma e calcular as proporções de peças dentro ou fora do padrão.

## 2. Tabelas de Frequência

``` r
# Usando o método de Sturges
tabela_agosto <- fdt(agosto, breaks = "Sturges")
tabela_setembro <- fdt(setembro, breaks = "Sturges")

# Exibindo as tabelas
tabela_agosto
```

```
##     Class limits  f   rf rf(%) cf cf(%)
##  [20.008,20.155)  0 0.00   0.0  0   0.0
##  [20.155,20.302)  3 0.07   7.5  3   7.5
##   [20.302,20.45)  5 0.12  12.5  8  20.0
##   [20.45,20.597) 20 0.50  50.0 28  70.0
##  [20.597,20.744)  9 0.22  22.5 37  92.5
##  [20.744,20.891)  3 0.07   7.5 40 100.0
##  [20.891,21.038)  0 0.00   0.0 40 100.0
```

``` r
tabela_setembro
```

```
##     Class limits  f   rf rf(%) cf cf(%)
##   [19.75,19.926)  0 0.00     0  0     0
##  [19.926,20.101)  2 0.04     4  2     4
##  [20.101,20.276) 22 0.44    44 24    48
##  [20.276,20.452) 11 0.22    22 35    70
##  [20.452,20.627) 10 0.20    20 45    90
##  [20.627,20.802)  5 0.10    10 50   100
##  [20.802,20.978)  0 0.00     0 50   100
```
Utilizei o comando breaks = "Sturges", com esse comando consigo definir automaticamente o número de classes com base no tamanho da amostra. Assim gerei as tabelas de frequência por classes. Para depois, criar os histogramas com frênqucia relativa, conforme o enunciado solicita.

## 3. Histogramas com frequência relativa

``` r
# Histograma - Agosto
plot(tabela_agosto, type = "fh", main = "Histograma - Agosto", ylab = "Frequência Relativa")
abline(v = LIE, col = "red", lwd = 2)
abline(v = LSE, col = "red", lwd = 2)
abline(v = 20.5 , col="blue", lwd = 2)
abline(v = 20.5325 , col="black", lwd = 2)
text(LIE, 0.2, "LIE", pos = 4, col = "red")
text(LSE, 0.2, "LSE", pos = 4, col = "red")
```

![](ativade-rmark_files/figure-latex/unnamed-chunk-3-1.pdf)<!-- --> 

``` r
# Histograma - Setembro
plot(tabela_setembro, type = "fh", main = "Histograma - Setembro", ylab = "Frequência Relativa")
abline(v = LIE, col = "red", lwd = 2)
abline(v = LSE, col = "red", lwd = 2)
abline(v = 20.5 , col="blue", lwd = 2)
abline(v = 20.3438 , col="black", lwd = 2)

text(LIE, 0.2, "LIE", pos = 4, col = "red")
text(LSE, 0.2, "LSE", pos = 4, col = "red")
```

![](ativade-rmark_files/figure-latex/unnamed-chunk-3-2.pdf)<!-- --> 

Para gerar os histogramas, utilizei a função type = "fh", indicando um histograma com frequência relativa (h). Visto que, o enunciado deseja comparar os meses.

Tracei linhas verticais vermelhas nos valores 20 mm e 21 mm, adicionei rótulos “LIE” e “LSE” próximos às linhas.
Melhorando a compreensão visual no gráfico.

## 4. Estatísticas Descritivas

``` r
# Média e desvio padrão
media_agosto <- mean(agosto)
dp_agosto <- sd(agosto)

media_setembro <- mean(setembro)
dp_setembro <- sd(setembro)

data.frame(
  Mês = c("Agosto", "Setembro"),
  Média = c(media_agosto, media_setembro),
  `Desvio Padrão` = c(dp_agosto, dp_setembro)
)
```

```
##        Mês   Média Desvio.Padrão
## 1   Agosto 20.5325     0.1367714
## 2 Setembro 20.3438     0.1977619
```
Foi calculado a média e o desvio padrão das amostras.
Ao gerar, a média mostra o centro do processo, e o desvio padrão indica a dispersão. Essa análise é essencial para avaliar se o processo precisa ser centralizado ou ajustado.

## 5. Proporção de peças dentro da especificação

``` r
# Função para calcular proporção de conformidade
calc_conformidade <- function(media, dp, LIE, LSE) {
  z1 <- (LIE - media) / dp
  z2 <- (LSE - media) / dp
  p <- pnorm(z2) - pnorm(z1)
  defeituosos <- (1 - p) * 100
  list(p = p * 100, defeituosos = defeituosos)
}

conf_agosto <- calc_conformidade(media_agosto, dp_agosto, LIE, LSE)
conf_setembro <- calc_conformidade(media_setembro, dp_setembro, LIE, LSE)

data.frame(
  Mês = c("Agosto", "Setembro"),
  `% Dentro das Especificações` = c(conf_agosto$p, conf_setembro$p),
  `% Defeituosos` = c(conf_agosto$defeituosos, conf_setembro$defeituosos)
)
```

```
##        Mês X..Dentro.das.Especificações X..Defeituosos
## 1   Agosto                     99.96353     0.03647178
## 2 Setembro                     95.84815     4.15184899
```
Transformei os limites em valores Z (escala padrão).
Para usar, a função pnorm() para calcular a probabilidade de uma peça cair entre os limites, assumindo distribuição normal.
O valor final representa a proporção de peças dentro da especificação.

Calculei o complemento da proporção dentro dos limites. Multiplicando por 100 para expressar em porcentagem de defeituosos.

Isso responde diretamente ao objetivo do enunciado: saber se o processo está gerando muita peça fora do padrão.



## 6. Conclusão

Em agosto, o processo está bem centrado (média ≈ 20.53 mm) e apresenta baixa variabilidade, com praticamente todas as peças dentro dos limites.

Em setembro, o processo apresenta média deslocada (≈ 20.33 mm) e maior variabilidade, resultando em uma proporção maior de peças fora da especificação.

Portanto,

- Para setembro: ajuste da média (centro do processo) e, se possível, redução da dispersão.

- Para agosto: manter o controle, pois o processo está dentro dos padrões.

## Questão 2. 

Numa fábrica, os diâmetros dos parafusos são normalmente distribuídos $X \sim \mathcal{N}(0{,}604;\ 0{,}003^2)$ se as especificações dos diâmetros são 0,600 ± 0,003. Qual a porcentagem de parafusos defeituosos produzidos.


## 1. Definindo os parâmetros  

``` r
mu <- 0.604       # média do processo
sigma <- 0.003    # desvio padrão
LIE <- 0.597      # limite inferior de especificação
LSE <- 0.603      # limite superior de especificação
```
De acordo com as informações dadas no enunciado. 

## 2. Calculando os valores Z, para padronizar

``` r
z1 <- (LIE - mu) / sigma  # z do limite inferior
z2 <- (LSE - mu) / sigma  # z do limite superior

z1  
```

```
## [1] -2.333333
```

``` r
z2  
```

```
## [1] -0.3333333
```
Transformei os limites de especifição em valores Z, padronizando. Para usar a tabela da normal padrão. 
Com esses resultados, temos que, um diâmetro de 0.597 mm está a 2,33 desvios abaixo da média e um diâmetro de 0.603 mm está a 0,33 desvios abaixo da média.

## 3. Calculando a proporção de parafusos dentro das especificações 

``` r
p <- pnorm(z2) - pnorm(z1)
p  
```

```
## [1] 0.359626
```
Como padronizei antes, usei a função pnorm() para calcular a área entre dois valores Z, no caso a proporção de peças boas. Onde o resultado se deu, 0.359626, ou seja, 35,96% das peças estão dentro da faixa da esquerda. 

## 4. Calculei a porcetagem de peças defeituosas

``` r
p_defeituosos <- (1 - p) * 100
p_defeituosos  
```

```
## [1] 64.0374
```
Feito o complemento, tudo que não está dentro dos limites, considerei defeituoso. Então, temos 64,03% de peças defeituosas. 

## 5. Conclusão

A fábrica está produzindo parafusos com uma média de 0,604 mm, ou seja, um pouco acima do ideal 0,600 mm.
Com isso, apenas 35,96% das peças estão dentro das especificações — o resto (64,03%) está fora do padrão e pode ser descartado.
Com esse resultado, posso considerar que o processo está mal ajustado. 

