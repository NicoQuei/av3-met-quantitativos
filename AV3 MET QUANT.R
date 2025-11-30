#######################
#      QUESTAO 1
#######################

# Cada pessoa joga uma moeda 8 vezes, chance de cara = 0.5

n = 50  
Caras = rbinom(n, size = 8, prob = 0.5)
Caras


barplot(dbinom(0:8, size = 8, prob = 0.5),
        names.arg = 0:8,
        main = "Distribuição Binomial - Número de Caras em 8 lançamentos")

plot(ecdf(Caras),
     main = "Distribuição Acumulada da Amostra",
     xlab = "Número de caras",
     ylab = "Probabilidade acumulada")


#######################
#      QUESTAO 2
#######################

# Mensagens q chegam por minuto em um grupo de WhatsApp. Em media chegam 4 msg por minuto.

n = 50  

Mensagens = rpois(n, lambda = 4)
Mensagens

barplot(
  dpois(0:15, lambda = 4),
  names.arg = 0:15,
  main = "Distribuição Poisson (λ = 4)",
  xlab = "Número de mensagens",
  ylab = "Probabilidade"
)

plot(
  ecdf(Mensagens),
  main = "Distribuição Acumulada da Amostra",
  xlab = "Mensagens por minuto",
  ylab = "Probabilidade acumulada"
)

#######################
#      QUESTAO 3
#######################

# Pesos de pessoas adultas, seguindo N(65, 5).

n = 50 

Peso = rnorm(n, mean = 65, sd = 5)
Peso

hist(
  Peso,
  main = "Histograma dos Pesos (N(65,5))",
  xlab = "Peso (kg)",
  freq = FALSE
)

curve(
  dnorm(x, mean = 65, sd = 5),
  add = TRUE,
  lwd = 2
)

#######################
#      QUESTAO 4
#######################

media = 35
desvio = 8
n = 1000   

tempos = rnorm(n, mean = media, sd = desvio)

mean(tempos)
sd(tempos)
summary(tempos)

hist(
  tempos,
  main = "Distribuição dos Tempos na Esteira (Academia)",
  xlab = "Tempo (minutos)",
  ylab = "Frequência",
  col = "lightblue",
  border = "black"
)

abline(v = media, col = "red", lwd = 2)

#Mesmo não sendo certeza total, o modelo tem mais chance de acertar o necessário do que de falhar. Então podemos considerar que ele passa no teste.

#######################
#      QUESTAO 5
#######################

# a)

lambda = 2

prob_a = ppois(1, lambda, lower.tail = FALSE)

prob_a

# b)

prob_b = ppois(4, lambda, lower.tail = FALSE)

prob_b

#######################
#      QUESTAO 6
#######################

# a)

n = 10
p = 0.9

prob_a = pbinom(7, size = n, prob = p, lower.tail = FALSE)
prob_a

# b)

prob_b = pbinom(7, size = n, prob = p)
prob_b

# c)

media = n * p
dp = sqrt(n * p * (1 - p))

media
dp

# d)

prob_d = pbinom(8, size = n, prob = p, lower.tail = FALSE)
prob_d

#######################
#      QUESTAO 7
#######################

mu = 2060
sigma = 150

# a) 
prob_a = pnorm(1900, mean = mu, sd = sigma, lower.tail = FALSE)
prob_a   

# b) 
prob_b = pnorm(1900, mean = mu, sd = sigma) - pnorm(1800, mean = mu, sd = sigma)
prob_b  

# c) 
min_qualidade = qnorm(0.025, mean = mu, sd = sigma)
min_qualidade 

# d)

p_more_1800 = pnorm(1800, mean = mu, sd = sigma, lower.tail = FALSE)

prob_d = pbinom(1, size = 4, prob = p_more_1800)
prob_d   

#######################
#      QUESTAO 8
#######################

mu = 2.5
sigma = 0.4

# a)

prob_a = pnorm(2, mean = mu, sd = sigma)
prob_a

# b)

prob_b = pnorm(3, mean = mu, sd = sigma) - pnorm(2, mean = mu, sd = sigma)
prob_b   # ~0.7888

# c)

prob_c = pnorm(3.2, mean = mu, sd = sigma, lower.tail = FALSE)
prob_c

# d)

lentas_esperado = 500 * prob_c
lentas_esperado   

# e)

tempo_90 = qnorm(0.90, mean = mu, sd = sigma)
tempo_90

#######################
#      QUESTAO 9
#######################

calcula_n_finita = function(N, e, alpha, p_hat){
  Z = qnorm(1 - alpha/2)                   
  numerador = N * p_hat * (1 - p_hat) * (Z^2)
  denominador = (N - 1) * (e^2) + p_hat * (1 - p_hat) * (Z^2)
  n = numerador / denominador
  n_arred = ceiling(n)
  return(n_arred)
}

# Exemplo 
calcula_n_finita(N = 10000, e = 0.05, alpha = 0.05, p_hat = 0.5)

#######################
#      QUESTAO 10
#######################

mu = 3000      
var = 400000   
sd = sqrt(var)
n = 50         

renda = rnorm(n, mu, sd)

mean(renda)
sd(renda)

t.test(renda, conf.level = 0.95)

#######################
#      QUESTAO 11
#######################

N = 1000
p = 0.01
e = 0.025
alpha = 0.05

Z = qnorm(1 - alpha/2)
numerador = N * p * (1 - p) * (Z^2)
denominador = (N - 1) * (e^2) + p * (1 - p) * (Z^2)
n = numerador / denominador
n_arred = ceiling(n)   

n_arred

#######################
#      QUESTAO 12
#######################

mean(base12$pessoas)
median(base12$pessoas)
sd(base12$pessoas)

mean(base12$renda)
median(base12$renda)
sd(base12$renda)

t.test(base12$pessoas, conf.level = 0.95)

t.test(base12$renda, conf.level = 0.95)

plot(base12$pessoas, base12$renda,
     xlab = "Número de Pessoas",
     ylab = "Renda Mensal (R$)")

modelo = lm(renda ~ pessoas, base12)
summary(modelo)
abline(modelo)