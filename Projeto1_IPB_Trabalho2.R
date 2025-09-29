#Buscar o dataset
getwd()
dados <- read.csv("walmart1.csv", # nome do ficheiro
                  header = TRUE, # a linha 1 tem os nomes das variáveis
                  sep = ",") # separador de campos
View(dados)
summary(dados$Weekly_Sales)

#Carregar livrarias
library(zoo)
library(lmtest)
library(forecast)
library(ggplot2)
library(fma)
library(expsmooth)
library(Mcomp)
library(fpp2)
library(graphics)
library(dplyr)
library(tidyverse)

#separar os dados entre as três lojas
l1 <- subset(dados, Store==1)
l2 <- subset(dados, Store==2)
l3 <- subset(dados, Store==3)

#visualizar o gráfico para cada loja
serie1 <- ts(l1$Weekly_Sales, frequency = 52)
serie1
autoplot(serie1)

serie2 <- ts(l2$Weekly_Sales, frequency = 52)
autoplot(serie2)

serie3 <- ts(l3$Weekly_Sales, frequency = 52)
autoplot(serie3)



#Gráfico das três lojas juntas
plot(serie1,col="red",ylim=c(300000,3500000),xlab="Tempo (anos)",ylab="Vendas semanais")+
lines(serie2,col="blue")+
lines(serie3,col="green")

#Gráfico das três lojas juntas e a média delas
plot(serie1,col="red",ylim=c(300000,3500000),xlab="Tempo (anos)",ylab="Vendas semanais")+
lines(serie2,col="blue")+
lines(serie3,col="green")+
lines((serie1+serie2+serie3)/3,col="purple")


plot(serie1+serie2+serie3,col="purple",ylim=c(3000000,6500000),xlab="Tempo (anos)",ylab="Vendas semanais")



#é perceptível a repetição da série (entre 40 e 60 semanas)
#coincide com a quantidade de semanas no ano: 52





#plot de a cada 52 semanas
plot(serie1[1:52],type="l", col="#660000",ylim=c(300000,3500000),xlab="Tempo (semanas)",ylab="Vendas semanais")+
  lines(serie1[53:104],col="#CC3333")+
  lines(serie1[105:156],col="#FF99CC")
#Há menos do que 156 valores em cada série, mas o R lê como "NA" e plota normalmente.


plot(serie2[1:52],type="l", col="#000066",ylim=c(300000,3500000),xlab="Tempo (semanas)",ylab="Vendas semanais")+
  lines(serie2[53:104],col="#0000FF")+
  lines(serie2[105:156],col="#00FFFF")

plot(serie3[1:52],type="l", col="#333300",ylim=c(300000,3500000),xlab="Tempo (semanas)",ylab="Vendas semanais")+
  lines(serie3[53:104],col="#339600")+
  lines(serie3[105:156],col="#66FF66")







#plot de todas as 3 lojas a cada 52 semanas
plot(serie1[1:52],type="l", col="#660000",ylim=c(300000,3500000),xlab="Tempo (semanas)",ylab="Vendas semanais")+
  lines(serie1[53:104],col="#CC3333")+
  lines(serie1[105:156],col="#FF99CC")+
  lines(serie2[1:52],col="#000066")+
  lines(serie2[53:104],col="#0000FF")+
  lines(serie2[105:156],col="#00FFFF")+
  lines(serie3[1:52],col="#333300")+
  lines(serie3[53:104],col="#339600")+
  lines(serie3[105:156],col="#66FF66")







#decomposição aditiva
dec1a <- decompose(serie1,"additive")
plot(dec1a)
dec2a <- decompose(serie2,"additive")
plot(dec2a)
dec3a <- decompose(serie3,"additive")
plot(dec3a)

dec_soma_a <- decompose(serie1+serie2+serie3,"additive")
plot(dec_soma_a)

#decomposição multiplicativa
dec1m <- decompose(serie1,"multiplicative")
plot(dec1m)
dec2m <- decompose(serie2,"multiplicative")
plot(dec2m)
dec3m <- decompose(serie3,"multiplicative")
plot(dec3m)

dec_soma_m <- decompose(serie1+serie2+serie3,"multiplicative")
plot(dec_soma_m)


#como saber se é mult ou adit?
dec_soma_a$random
dec_soma_m$random

plot(dec_soma_a$random, col="blue", ylab="random")+
lines(dec_soma_m$random, col="green")

summary(dec_soma_a$random)
summary(dec_soma_m$random)

#o erro é menor quando se usa tendência multiplicativa





#Previsões


#códigos com hw(), que não são possíveis executar
hw_aditivo <- hw(serie1+serie2+serie3,seasonal="additive")
hw_mult <- hw(serie1+serie2+serie3,seasonal="multiplicative")



#Método de Holt-Winters aditivo:
hw_aditivo <- HoltWinters(serie1+serie2+serie3,seasonal="additive")
summary(hw_aditivo)
plot(hw_aditivo)
acf(serie1+serie2+serie3,plot=TRUE,lag.max=12)
residuals(hw_aditivo)
plot(residuals(hw_aditivo))

forecast(hw_aditivo)
plot(forecast(hw_aditivo))

acf(residuals(hw_aditivo))
checkresiduals(hw_aditivo,plot=TRUE)

#Método de Holt-Winters multiplicativo:
hw_mult <- HoltWinters(serie1+serie2+serie3,seasonal="multiplicative")
summary(hw_mult)
plot(hw_mult)
acf(serie1+serie2+serie3,plot=TRUE,lag.max=12)
residuals(hw_mult)
plot(residuals(hw_mult))

forecast(hw_mult)
plot(forecast(hw_mult))

acf(residuals(hw_mult))
checkresiduals(hw_mult,plot=TRUE)



#accuracy
accuracy(forecast(hw_aditivo))
accuracy(forecast(hw_mult))




#outros modelos, apenas para fins de comparação

#AES:
AES <- ses(serie1+serie2+serie3, h=24)
summary(AES)
autoplot(AES)
accuracy(AES)
residuals(AES)
plot(residuals(AES))
acf(residuals(AES))
checkresiduals(AES,plot=TRUE)

#Método de Holt:
holt <- holt(serie1+serie2+serie3,h=24)
summary(holt)
autoplot(holt)
accuracy(holt)
residuals(holt)
plot(residuals(holt))
acf(residuals(holt))
checkresiduals(holt,plot=TRUE)



#comparação dos modelos
tabela_compara <- as.table(rbind(accuracy(AES),accuracy(holt), accuracy(forecast(hw_aditivo)),accuracy(forecast(hw_mult))))
tabela_compara
#conclusões: 
#os métodos com menor erro são os de Holt-Winters, tanto multiplicativo como aditivo.



#Análise dos erros

plot(residuals(hw_mult))+
  abline(h=0)

shapiro=shapiro.test(residuals(hw_mult))
show(shapiro)



##########################



#Buscando correlações entre "Weekly_Sales" e:
#Holiday_Flag
#Temperature   
#Fuel_Price         
#CPI
#Unemployment  





#Analise de feriados
plot(dados$Holiday_Flag)#mostra todos em 400+ entradas.

plot(dados$Holiday_Flag[1:143], pch=19) #loja 1
plot(dados$Holiday_Flag[144:286], pch=19) #loja 2
plot(dados$Holiday_Flag[287:429], pch=19) #loja 3
#nota-se que os três gráficos são coincidentes
#isso indica que os feriados são os mesmos nas três lojas, não há divergência
#poderemos usar somente os feriados de uma das lojas como referência

#limpar para mostrar apenas quando TEM feriado
dados$Holiday_Flag[dados$Holiday_Flag==0] <- NA
dados$Holiday_Flag
plot(dados$Holiday_Flag[287:429], pch=19) #ex, na loja 3

#feriados com sobreposição de anos
plot(dados$Holiday_Flag[1:52])+
  lines(dados$Holiday_Flag[53:104])+
  lines(dados$Holiday_Flag[105:143])
#há apenas 4 feriados, todos os anos na mesma semana

plot(dados$Holiday_Flag[1:52]*2500000)

feriados <- which(dados$Holiday_Flag[1:52] %in% 1)  
feriados

feriados_tot <- which(dados$Holiday_Flag[1:143] %in% 1)  
feriados_tot


#Gráfico das vendas pelo tempo com indicação dos feriados (anos sobrepostos)
plot(serie1[1:52],type="l", col="#660000",ylim=c(300000,3500000),xlab="Tempo (semanas)",ylab="Vendas semanais")+
  lines(serie1[53:104],col="#CC3333")+
  lines(serie1[105:156],col="#FF99CC")+
  lines(serie2[1:52],col="#000066")+
  lines(serie2[53:104],col="#0000FF")+
  lines(serie2[105:156],col="#00FFFF")+
  lines(serie3[1:52],col="#333300")+
  lines(serie3[53:104],col="#339600")+
  lines(serie3[105:156],col="#66FF66")+
  abline(v=feriados, col="grey")

#Gráfico das vendas pelo tempo com indicação dos feriados (todo o tempo)
plot(serie1,col="red",ylim=c(300000,3500000),xlab="Tempo (anos)",ylab="Vendas semanais")+
  lines(serie2,col="blue")+
  lines(serie3,col="green")+
  abline(v=(feriados_tot/52+1), col="grey")

#Vendas totais com indicação dos feriados (todo o tempo)
plot(serie1+serie2+serie3,col="purple",ylim=c(3000000,6500000),xlab="Tempo (anos)",ylab="Vendas semanais")+
  abline(v=(feriados_tot/52+1), col="grey")



#gráficos feitos anteriormente mostram (visualmente) um aumento nas vendas perto das datas comemorativas
#é difícil analisar de imediato pois os feriados impactam as vendas não só na semana em que ocorrem mas também anteriormente
#focaremos nas demais análises

plot(l1$Holiday_Flag,l1$Weekly_Sales)
modeloVFeriado1 <- lm(Weekly_Sales~Holiday_Flag,data=l1)
summary(modeloVFeriado1)
abline(modeloVFeriado1,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear
#p-value: 0.0196





#Analisar correlação entre vendas e temperatura

#loja 1
plot(l1$Temperature,l1$Weekly_Sales) #Diagrama da dispersão
modeloVT1 <- lm(Weekly_Sales~Temperature,data=l1)
summary(modeloVT1)
#           Estimate      Std. Error    t value     Pr(>|t|)    
#(Intercept) 1721769.1    62695.7      27.462      < 2e-16 ***
#Temperature   -2437.6      898.6      -2.713      0.00751 ** 

#y = 1721769.1 - 2437.6*x + e

plot(l1$Temperature,l1$Weekly_Sales)
abline(modeloVT1,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear



#loja 2
plot(l2$Temperature,l2$Weekly_Sales) #Diagrama da dispersão
modeloVT2 <- lm(Weekly_Sales~Temperature,data=l2)
summary(modeloVT2)
#y=2237280 - 4567x + e
plot(l2$Temperature,l2$Weekly_Sales) #Diagrama da dispersão
abline(modeloVT2,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear

#loja 3
plot(l3$Temperature,l3$Weekly_Sales) #Diagrama da dispersão
modeloVT3 <- lm(Weekly_Sales~Temperature,data=l3)
summary(modeloVT3)
#y=501484.2 - 1382.8 + e
plot(l3$Temperature,l3$Weekly_Sales)
abline(modeloVT3,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear

#quanto menor a temperatura, maiores são as vendas




#Analisar correlação entre vendas e preço da gasolina

#loja 1
plot(l1$Fuel_Price,l1$Weekly_Sales) #Diagrama da dispersão
modeloVFuel1 <- lm(Weekly_Sales~Fuel_Price,data=l1)
summary(modeloVFuel1)
#           Estimate   Std. Error t value Pr(>|t|)    
#(Intercept)  1408835      99060  14.222   <2e-16 ***
#Fuel_Price     45479      30501   1.491    0.138
#y = 1408835 + 45479*x + e
plot(l1$Fuel_Price,l1$Weekly_Sales)
abline(modeloVFuel1,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear


#loja 2
plot(l2$Fuel_Price,l2$Weekly_Sales) #Diagrama da dispersão
modeloVFuel2 <- lm(Weekly_Sales~Fuel_Price,data=l2)
summary(modeloVFuel2)
#y = 2277438 - 109230*x + e
plot(l2$Fuel_Price,l2$Weekly_Sales)
abline(modeloVFuel2,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear
#p-value: 0.01874

#loja 3
plot(l3$Fuel_Price,l3$Weekly_Sales) #Diagrama da dispersão
modeloVFuel3 <- lm(Weekly_Sales~Fuel_Price,data=l3)
summary(modeloVFuel3)
#y = 353534 + 15272*x + e
plot(l3$Fuel_Price,l3$Weekly_Sales)
abline(modeloVFuel3,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear

#não pode-se afirmar que há relação entre o preço do combustível e as vendas




#Analisar correlação entre vendas e CPI

#loja 1
plot(l1$CPI,l1$Weekly_Sales) #Diagrama da dispersão
modeloVCPI1 <- lm(Weekly_Sales~CPI,data=l1)
summary(modeloVCPI1)
#y = -190192 + 8081 *x + e
plot(l1$CPI,l1$Weekly_Sales)
abline(modeloVCPI1,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear
#p-value: 0.006794

#loja 2
plot(l2$CPI,l2$Weekly_Sales) #Diagrama da dispersão
modeloVCPI2 <- lm(Weekly_Sales~CPI,data=l2)
summary(modeloVCPI2)
#y = 2662677 - 3417*x + e
plot(l2$CPI,l2$Weekly_Sales)
abline(modeloVCPI2,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear


#loja 3
plot(l3$CPI,l3$Weekly_Sales)
modeloVCPI3 <- lm(Weekly_Sales~CPI,data=l3)
summary(modeloVCPI3)
#y = -324351.3 + 3314.0*x + e
plot(l3$CPI,l3$Weekly_Sales)
abline(modeloVCPI3,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear
#p-value: 0.0001131


#não pode-se afirmar que há relação entre o preço do combustível e as vendas




#Analisar correlação entre vendas e desemprego

#loja 1
plot(l1$Unemployment,l1$Weekly_Sales) #Diagrama da dispersão
modeloVDes1 <- lm(Weekly_Sales~Unemployment,data=l1)
summary(modeloVDes1)
#y = 1858277 - 39816 *x + e
plot(l1$Unemployment,l1$Weekly_Sales)
abline(modeloVDes1,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear

#loja 2
plot(l2$Unemployment,l2$Weekly_Sales) #Diagrama da dispersão
modeloVDes2 <- lm(Weekly_Sales~Unemployment,data=l2)
summary(modeloVDes2)
#y = 1730460 + 25616 *x + e
plot(l2$Unemployment,l2$Weekly_Sales)
abline(modeloVDes2,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear

#loja 3
plot(l3$Unemployment,l3$Weekly_Sales)
modeloVDes3 <- lm(Weekly_Sales~Unemployment,data=l3)
summary(modeloVDes3)
#y = 573970 - 23863 *x + e
plot(l3$Unemployment,l3$Weekly_Sales)
abline(modeloVDes3,lty=1,lwd=3,col="red") #Estimando a reta de regressão linear
#p-value: 0.005631

###############################




##Teste à normalidade

l1v <- subset(dados, Store == "1",select = c(Store,Weekly_Sales))
modelol1 <- aov(Weekly_Sales~Store, data=l1v)
summary(modelol1)
shapiro.test(residuals(modelol1))
plot(residuals(modelol1))

l2v <- subset(dados, Store == "2", select = c(Store,Weekly_Sales))
modelol2 <- aov(Weekly_Sales~Store, data=l2v)
shapiro.test(residuals(modelol2))
plot(residuals(modelol2))

l3v <- subset(dados, Store == "3", select = c(Store,Weekly_Sales))
modelol3 <- aov(Weekly_Sales~Store, data=l3v)
shapiro.test(residuals(modelol3))
plot(residuals(modelol3))

#Função de Autocorrelação
l1ks <- subset(dados, Store =="1", select = c(Weekly_Sales))
testeKSl1 <- ks.test(l1ks,"pnorm",10,1,alternative = "t")
print(testeKSl1)

l2ks <- subset(dados, Store == "2", select = c(Weekly_Sales))
testeKSl2 <- ks.test(l2ks,"pnorm",10,1,alternative="t")
print(testeKSl2)

l3ks <- subset(dados, Store == "3", select = c(Weekly_Sales))
testeKSl3 <- ks.test(l3ks,"pnorm",10,1,alternative="t")
print(testeKSl3)

