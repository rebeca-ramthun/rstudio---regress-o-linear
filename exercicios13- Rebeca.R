#1
#a
periodo_armazenamento = c(1,45,90,135,180)
vitamina_c = c(4.09,3.27,2.45,3.27,1.64)
dados = data.frame(periodo_armazenamento,vitamina_c)
dados

plot(dados$periodo_armazenamento, dados$vitamina_c,
     xlab = "Período de armazenamento (dias)",
     ylab = "Teor de Vitamina C",
     main = "Vitamina C x Tempo de Armazenamento")

#b
reglim = lm(vitamina_c~periodo_armazenamento, dados)
reglim
residuo = resid(reglim)
#c
prever = predict(reglim, data.frame(periodo_armazenamento=20))
#d
result = data.frame(periodo_armazenamento, vitamina_c, prever, residuo)
result
plot(periodo_armazenamento, vitamina_c)
abline(reglim, col=2)
segments(result$periodo_armazenamento,
         result$vitamina_c,
         result$periodo_armazenamento,
         result$prever,
         col=4)
#e
#possível notar uma tendência decrescente do teor de vitamina C com o tempo de armazenamento.
#observando os resíduos, alguns pontos distanciam-se mais da reta.

#2
#a
x = c(5.2,5.1,4.9,4.6,4.7,4.8,4.6,4.9)
y = c(13,15,18,20,19,17,21,16)
dados2 = data.frame(x,y)
dados2
plot(dados2$x, dados2$y,
     xlab = "horas de treinamento",
     ylab = "tempo para completar o trabalho",
     main = "Treinamento x Tempo")

#b
reglim2 = lm(y~x,dados2)
reglim2
summary(reglim2)

#c
plot(x,y)
abline(reglim2, col=2)

#d
summary(reglim2)$r.squared

#foi observada uma variabilidade de 92% no tempo para completar o trabalho.

