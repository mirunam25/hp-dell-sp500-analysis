setwd("C:/Users/HP/Desktop/tema_micro")
date_actiuni<-read.csv("date.csv",sep=";",header=T)
str(date_actiuni)
date_actiuni<-data.frame(date_actiuni$Date, date_actiuni$PretHP, date_actiuni$PretDell, date_actiuni$PretSP500)
colnames(date_actiuni)<-c("Data", "Pret_HP", "Pret_Dell", "Pret_SP500")


rentabilitate_hp<-c(252)
rentabilitate_hp[1]=0
for(i in 2:length(date_actiuni$Pret_HP))
{
  rentabilitate_hp[i]<-(date_actiuni$Pret_HP[i]/date_actiuni$Pret_HP[i-1])-1
}

rentabilitate_dell<-c(252)
rentabilitate_dell[1]=0
for(i in 2:length(date_actiuni$Pret_Dell))
{
  rentabilitate_dell[i]<-(date_actiuni$Pret_Dell[i]/date_actiuni$Pret_Dell[i-1])-1
}

rentabilitate_sp<-c(252)
rentabilitate_sp[1]=0
for(i in 2:length(date_actiuni$Pret_SP500))
{
  rentabilitate_sp[i]<-(date_actiuni$Pret_SP500[i]/date_actiuni$Pret_SP500[i-1])-1
}

rentabilitate<-data.frame(date_actiuni, rentabilitate_hp, rentabilitate_dell, rentabilitate_sp)

date_actiuni<-rentabilitate

summary(date_actiuni)


m<-matrix(nrow=2,ncol=6)
m[1,1] <-date_actiuni$Pret_HP[which.min(date_actiuni$Pret_HP)] 
m[1,2] <-date_actiuni$Data[which.min(date_actiuni$Pret_HP)]
m[1,3] <-date_actiuni$Pret_Dell[which.min(date_actiuni$Pret_Dell)]
m[1,4] <-date_actiuni$Data[which.min(date_actiuni$Pret_Dell)]
m[1,5] <-date_actiuni$Pret_SP500[which.min(date_actiuni$Pret_SP500)]
m[1,6] <-date_actiuni$Data[which.min(date_actiuni$Pret_SP500)]
m[2,1] <-date_actiuni$Pret_HP[which.max(date_actiuni$Pret_HP)]
m[2,2] <-date_actiuni$Data[which.max(date_actiuni$Pret_HP)]
m[2,3] <-date_actiuni$Pret_Dell[which.max(date_actiuni$Pret_Dell)]
m[2,4] <-date_actiuni$Data[which.max(date_actiuni$Pret_Dell)]
m[2,5] <-date_actiuni$Pret_SP500[which.max(date_actiuni$Pret_SP500)]
m[2,6] <-date_actiuni$Data[which.max(date_actiuni$Pret_SP500)]
rownames(m) <- c("minim","maxim")
colnames(m) <- c("HP","data_HP","Dell","data_Dell","SP500","data_SP500")
m

par(mfrow=c(3,1))
plot(date_actiuni$Pret_HP,col="red",type="l",main="Evolutia Pretului HP",lwd=2, ylab="Pret HP $")
plot(date_actiuni$Pret_Dell,col="blueviolet",type="l",main="Evolutia Pretului Dell",lwd=2, ylab="Pret Dell $")
plot(date_actiuni$Pret_SP500,col="cyan",type="l",main="Evolutia Pretului SP500",lwd=2, ylab="Pret SP500 $")


#Pretu HP a inregistrat un trend crescator, urmat de o descrestere, in perioada analizata de 1.04.2024-1.04.2025, 
#Pretul minim de 27.62 a fost atins pe data de 18.04.2024, 
#perioada in care compania WEX Inc a inceput un proces împotriva HP, acuzând-o de încălcarea mărcii comerciale prin utilizarea 
#denumirii „WEX” pentru o platformă software lansată de HP
#Pretul maxim de 39.30 a fost atins pe data de 25.11.2024
#perioada in care HP a lansat programul HP Amplify AI


#Pretu Dell a oscilat perioada analizata 1.04.2024-1.04.2025, 
#a inregistrat o crestere in care a atins maximul 179.21 in data de 29.05.2024
#perioada in care Dell a lansat Dell AI Factory
#apoi a avut o descrestere semnificativa unde a atins minimul de 87.89 pe data de 7.08.2024,
#in acea perioada investitori majori ai companiei, precum Silver Lake, au vandut actiuni in valoare de peste 3.4 milioane dolari
#dupa a prezentat o crestere, urmata de o descrestere usoara


#Pretul indicelui de piata SP500 a inregistrat un trend crescator in perioada 1.04.2024-1.04.2025, 
#atigand maximul de 6144 pe data de 19.02.2025
#minimul de 4967 a fost inregistrat pe data de 19.04.2024, 


ma<-matrix(nrow=2,ncol=6)
ma[1,1] <-date_actiuni$rentabilitate_hp[which.min(date_actiuni$rentabilitate_hp)] 
ma[1,2] <-date_actiuni$Data[which.min(date_actiuni$rentabilitate_hp)]
ma[1,3] <-date_actiuni$rentabilitate_dell[which.min(date_actiuni$rentabilitate_dell)]
ma[1,4] <-date_actiuni$Data[which.min(date_actiuni$rentabilitate_dell)]
ma[1,5] <-date_actiuni$rentabilitate_sp[which.min(date_actiuni$rentabilitate_sp)]
ma[1,6] <-date_actiuni$Data[which.min(date_actiuni$rentabilitate_sp)]
ma[2,1] <-date_actiuni$rentabilitate_hp[which.max(date_actiuni$rentabilitate_hp)]
ma[2,2] <-date_actiuni$Data[which.max(date_actiuni$rentabilitate_hp)]
ma[2,3] <-date_actiuni$rentabilitate_dell[which.max(date_actiuni$rentabilitate_dell)]
ma[2,4] <-date_actiuni$Data[which.max(date_actiuni$rentabilitate_dell)]
ma[2,5] <-date_actiuni$rentabilitate_sp[which.max(date_actiuni$rentabilitate_sp)]
ma[2,6] <-date_actiuni$Data[which.max(date_actiuni$rentabilitate_sp)]
rownames(ma) <- c("minim","maxim")
colnames(ma) <- c("ren_HP","data_ren_HP","ren_Dell","data_ren_Dell","ren_SP500","data_ren_SP500")
ma


par(mfrow=c(3,1))
plot(date_actiuni$rentabilitate_hp,col="red",type="l",main="Evolutia Rentabilitatii Pretului HP",lwd=2, ylab="Rentabilitate HP $")
plot(date_actiuni$rentabilitate_dell,col="blueviolet",type="l",main="Evolutia Rentabilitatii Pretului Dell",lwd=2, ylab="Rentabilitate Dell $")
plot(date_actiuni$rentabilitate_sp,col="cyan",type="l",main="Evolutia Rentabilitatii Pretului SP500",lwd=2, ylab="Rentabilitate SP500 $")

#Rentabilitatea Pretului HP are o volatilitate redusa, constanta in perioada analizata, insa au existat 2 devieri semnificative
#in momentul in care s-a atins maximul de 0.16 in data de 30.05.2024 
#si in momentul in care s-a atins minimul de -0.11 in data de 27.11.2024

#Rentabilitatea Pretului Dell este mai volatila, reactionand mai puternic la schimbarile pietei, in general este 
#constanta in perioafda analizata, maximul ajugand la 0.11 in data de 15.05.2024
#avand o scadere brusca imediat in perioada urmatoare ajugand la -0.17 in data de 31.05.2024

#Rentabilitatea Pretului SP500 prezinta o volatilitate ridicata, in comparatie cu rentabilitatile preturilor HP
#si Dell, prezetand niste cresteri si scaderi bruste
#Atinde minimul de -0.029 pe 05.08.2024 si maximul de 0.025 pe 06.11.2024


#install.packages("moments")
library(moments)
sk_HP <- skewness(date_actiuni$Pret_HP)
sk_Dell <- skewness(date_actiuni$Pret_Dell)
sk_SP500 <- skewness(date_actiuni$Pret_SP500)
sk_HP 
sk_Dell
sk_SP500

k_HP <- kurtosis(date_actiuni$Pret_HP)
k_Dell <- kurtosis(date_actiuni$Pret_Dell)
k_SP500 <- kurtosis(date_actiuni$Pret_SP500)
k_HP 
k_Dell 
k_SP500

m1 <- matrix(nrow=2,ncol=3)
m1[1,1] <-sk_HP 
m1[1,2] <-sk_Dell
m1[1,3] <-sk_SP500
m1[2,1] <-k_HP  
m1[2,2] <-k_Dell
m1[2,3] <-k_SP500
m1
rownames(m1) <- c("skewness","kurtosis")
colnames(m1) <- c("HP","Dell","SP500")
m1

#Valoarea coeficientului de asimetire skewness pentru pretul HP este -0.56 < 0, ceea ce semnifica o asimetrie la stanga, negativa 
#iar valoarea coeficientului de aplatizare kurtosis pentru pretul HP este 2.22 < 3, semnificand o distributia platicurtica

#Valoarea coeficientului de asimetire skewness pentru pretul Dell este 0.36 > 0, ceea ce semnifica o asimetrie la dreapta, pozitiva
#iar valoarea coeficientului de aplatizare kurtosis pentru pretul Dell 3.42 > 3, semnificand o distributie leptocuritica

#Valoarea coeficientului de asimetire skewness pentru pretul SP500 este -0.27 < 0, ceea ce semnifica o asimetrie la stanga, negativa 
#iar valoarea coeficientului de aplatizare kurtosis pentru pretul SP500 2.04 < 3, semnificand o distributie platicurtica


par(mfrow=c(1,3))
hist(date_actiuni$Pret_HP,col="brown2",main="Histograma Pret HP")
hist(date_actiuni$Pret_Dell,col="chartreuse4", main="Histograma Pret Dell")
hist(date_actiuni$Pret_SP500,col="cyan3", main="Histograma Pret SP500")

#Histograma Pretului HP, prezinta o forma leptocurtica, valorile mai mari fiind situate in partea dreapta, prezetand o asimetrie la stanga
#Histograma Pretului Dell, prezinta o forma platicurtica, valorile mai mari fiind situate in partea stanga, prezetand o asimetrie la dreapta
#Histograma Pretului SP500, prezinta o forma leptocurtica, valorile mai mari sunt situate in partea stanga, prezetand o asimetrie la stanga
#Valorile coeficientilor skewness si kurtosis confirma interpretarile vizuale ale histogramelor


sk_rHP <- skewness(date_actiuni$rentabilitate_hp)
sk_rDell <- skewness(date_actiuni$rentabilitate_dell)
sk_rSP500 <- skewness(date_actiuni$rentabilitate_sp)
sk_rHP 
sk_rDell
sk_rSP500

k_rHP <- kurtosis(date_actiuni$rentabilitate_hp)
k_rDell <- kurtosis(date_actiuni$rentabilitate_dell)
k_rSP500 <- kurtosis(date_actiuni$rentabilitate_sp)
k_rHP 
k_rDell 
k_rSP500


m2 <- matrix(nrow=2,ncol=3)
m2[1,1] <-sk_rHP 
m2[1,2] <-sk_rDell
m2[1,3] <-sk_rSP500
m2[2,1] <-k_rHP  
m2[2,2] <-k_rDell
m2[2,3] <-k_rSP500
rownames(m2) <- c("skewness","kurtosis")
colnames(m2) <- c("ren HP","ren Dell","ren SP500")
m2

#Valoarea coeficientului de asimetire skewness pentru rentabilitatea pretului HP este 1.13 > 0, semnificand o asimetrie la dreapta, pozitiva
#iar valoarea coeficientului de aplatizare kurtosis pentru rentabilitatea pretului HP 22.26 > 3, ceea ce semnifica o distributie  leptocuritica

#Valoarea coeficientului de asimetire skewness pentru rentabilitatea pretului Dell este -0.67 < 0, semnificand o asimetrie la stanga, negativa
#iar valoarea coeficientului de aplatizare kurtosis pentru rentabilitatea pretului Dell 6.45 > 3, ceea ce semnifica o distributie leptocuritica

#Valoarea coeficientului de asimetire skewness pentru rentabilitatea pretului SP500 este -0.51 < 0, semnificand o asimetrie la stanga, negativa
#iar valoarea coeficientului de aplatizare kurtosis pentru rentabilitatea pretului SP500 4.04 > 3, ceea ce semnifica o distributie leptocuritica


par(mfrow=c(1,3))
hist(date_actiuni$rentabilitate_hp,col="brown2",main="Histograma Rentabilitate Pret HP")
hist(date_actiuni$rentabilitate_dell,col="chartreuse4", main="Histograma Rentabilitate Pret Dell")
hist(date_actiuni$rentabilitate_sp,col="cyan3", main="Histograma Rentabilitate Pret SP500")

#Histograma Rentabilitatii Pretului HP, prezinta o forma leptocurtica, valorile mai mari sunt situate in partea dreapta, prezetand o asimetrie la stanga
#Histograma  Rentabilitatii Pretului Dell, prezinta o forma platicurtica, valorile mai mari sunt situate in partea stanga, prezetand o asimetrie la dreapta
#Histograma  Rentabilitatii Pretului SP500, prezinta o forma leptocurtica, valorile mai mari sunt sitaute in partea stanga, prezetand o asimetrie la stanga
#Valorile coeficientilor skewness si kurtosis confirma interpretarile vizuale ale histogramelor


sd_HP<-sd(date_actiuni$Pret_HP)
sd_rHP<-sd(date_actiuni$rentabilitate_hp)

sd_Dell<-sd(date_actiuni$Pret_Dell)
sd_rDell<-sd(date_actiuni$rentabilitate_dell)

sd_SP500<-sd(date_actiuni$Pret_SP500)
sd_rSP500<-sd(date_actiuni$rentabilitate_sp)

sd_HP
sd_Dell
sd_SP500

#Abaterea standard a pretului HP este de 3.026, este o variatie moderata a preturilor, ceea ce indica o stabilitate a preturiloe
#Abaterea standard a pretului Dell este de 15.67, este o variatie destul de ridicata, sugerand volatilitatea mai mare a preturilor
#Abaterea standard a pretului SP500 este de 308.66, este o variatie ridicata, insa normala pentru un indice de piata

sd_rHP 
sd_rDell
sd_rSP500

#Abaterea standard a rentabilitatii pretului HP este de 0.02 , este o variatie mica, sugerand stabilitate
#Abaterea standard a rentabilitatii pretului Dell este de 0.033, este o variatie mai mare, sugerand ca ar fi mai riscanta fata de HP
#Abaterea standard a rentabilitatii pretului SP500 este de 0.008 , este o variatie mica, sugerand stabilitate si siguranta


cv_HP<-sd(date_actiuni$Pret_HP)/mean(date_actiuni$Pret_HP)
cv_Dell<-sd(date_actiuni$Pret_Dell)/mean(date_actiuni$Pret_Dell)
cv_SP500<-sd(date_actiuni$Pret_SP500)/mean(date_actiuni$Pret_SP500)


cv_rHP<-sd(date_actiuni$rentabilitate_hp)/mean(date_actiuni$rentabilitate_hp)
cv_rDell<-sd(date_actiuni$rentabilitate_dell)/mean(date_actiuni$rentabilitate_dell)
cv_rSP500<-sd(date_actiuni$rentabilitate_sp)/mean(date_actiuni$rentabilitate_sp)


cv_HP
cv_Dell
cv_SP500

#Coeficientul de variatie al pretului HP este 0.089, prezinta o volatilitate medie, fiind destul de stabil
#Coeficientul de variatie al pretului Dell este 0.13, prezinta o volatilitate ridicata, avand un risc mai mare
#Coeficientul de variatie al pretului SP500 este 0.05, prezinta o volatilitate scazuta, inicand cel mai mic risc

cv_rHP
cv_rDell
cv_rSP500

#Coeficientul de variatie al rentabilitatii pretului HP este -151.585, prezinta o volatilitate foarte mare
#Coeficientul de variatie al rentabilitatii pretului Dell este -69.188, prezinta o volatilitate foarte mare, insa mai mica decat cea a HP-ului
#Coeficientul de variatie al rentabilitatii pretului SP500 este 27.23, prezinta o volatilitate medie

m3 <- matrix(nrow=2,ncol=6)
m3[1,1] <-sd_HP
m3[1,2] <-sd_Dell
m3[1,3] <-sd_SP500
m3[1,4] <-sd_rHP
m3[1,5] <-sd_rDell
m3[1,6] <-sd_rSP500
m3[2,1] <-cv_HP
m3[2,2] <-cv_Dell
m3[2,3] <-cv_SP500
m3[2,4] <-cv_rHP
m3[2,5] <-cv_rDell
m3[2,6] <-cv_rSP500
rownames(m3) <- c("sd","cv")
colnames(m3) <- c("HP","Dell","SP500","ren HP", "ren Dell","ren SP500")
m3

#seria de preturi HP este omogena, valorile nu se abat foarte mult de la medie, media este reprezentativa
#seria de preturi Dell este omogena, valorile nu se abat foarte mult de la medie, media este reprezentativa
#seria de preturi SP500 este omogena, valorile nu se abat foarte mult de la medie, media este reprezentativa

#seria de rentabilitate a preturilor HP este eterogena, valorile se abat de la medie, media nu este reprezentativa
#seria de rentabilitate a preturilor Dell este eterogena, valorile se abat de la medie, media nu este reprezentativa
#seria de rentabilitate a preturilor SP500 este omogena, valorile nu se abat foarte mult de la medie, media este reprezentativa


cor(date_actiuni[,2:4])
matr_cor<-cor(date_actiuni[,2:4])

library(corrplot)
#install.packages("corrplot")

par(mfrow=c(1,1))
corrplot(matr_cor)
corrplot(matr_cor, method="number", type="upper")


#corelatia dintre Pret HP si Pret Dell este 0.40, este o corelatie pozitiva, nu este foarte puternica, cand pretul HP creste poate exista tendita ca pretul Dell sa creasca
#corelatia dintre Pret HP si Pret SP500 este 0.41, este o corelatie pozitiva, nu este foarte puternica, cand pretul SP500 creste poate exista tendita ca pretul HP sa creasca
#corelatia dintre Pret Dell si Pret SP500 este -0.19, este o corelatie negativa, slaba, cand pretul SP500 creste poate exista tendita ca pretul Dell sa scada

cor(date_actiuni[,5:7])
matr_cor2<-cor(date_actiuni[,5:7])
par(mfrow=c(1,1))
corrplot(matr_cor2)
corrplot(matr_cor2, method="number", type="upper")

#corelatia dintre rentabilitatea pretului HP si rentabilitatea pretului Dell este 0.41, este o corelatie pozitiva, moderata, cand rentabilitatea pretului HP creste poate exista tendita ca rentabilitatea pretului Dell sa creasca
#corelatia dintre rentabilitatea pretului HP si rentabilitatea pretului SP500 este 0.34, este o corelatie pozitiva, nu este foarte puternica, cand rentabilitatea pretului SP500 creste poate exista tendita ca rentabilitatea pretului HP sa creasca
#corelatia dintre rentabilitatea pretului Dell si rentabilitatea pretului SP500 este 0.51 , este o corelatie pozitiva, moderata, cand rentabilitatea pretului SP500 creste poate exista tendita ca rentabilitatea pretului Dell sa creasca


par(mfrow=c(3,1))
boxplot(date_actiuni$Pret_HP,main="Boxplot Pret HP", col="brown2", horizontal=TRUE)
boxplot(date_actiuni$Pret_Dell,main="Boxplot Pret Dell", col="chartreuse4", horizontal=TRUE)
boxplot(date_actiuni$Pret_SP500,main="Boxplot Pret SP500", col="cyan3", horizontal=TRUE)


boxplot(date_actiuni$Pret_HP)$out
#nu exista outlieri in perioada analizata
boxplot(date_actiuni$Pret_Dell)$out
#in perioada 28-30 mai 2024, Dell a lansat Dell AI Factory, destinata accelerării adoptarii AI, 
#preurile crescand in acea perioada,prezetand valori extreme in acea perioada
boxplot(date_actiuni$Pret_SP500)$out
#nu exista outlieri in perioada analizata


par(mfrow=c(3,1))
boxplot(date_actiuni$rentabilitate_hp,main="Boxplot Rentabilitate HP", col="brown2", horizontal=TRUE)
boxplot(date_actiuni$rentabilitate_dell,main="Boxplot Rentabilitate Dell", col="chartreuse4", horizontal=TRUE)
boxplot(date_actiuni$rentabilitate_sp,main="Boxplot Rentabilitate SP500", col="cyan3", horizontal=TRUE)

boxplot(date_actiuni$rentabilitate_hp)$out
#30-31.05.2024: in acea perioada HP si-a prezentat rezultatele financiare pentru al doilea trimestru
#in perioada 25.07.2024-2.08.2024 HP si-a prezentat noile inovatii in tehnologia de imprimare
#pe 26.11.2024 perioada in care HP a lansat programul HP Amplify AI 
boxplot(date_actiuni$rentabilitate_dell)$out
#in data de 29-31.05.2024 perioada in care Dell a lansat Dell AI Factory
#15.05.2024: Dell a raportat un incident de securitate, unde datele a peste 49 milioane de clienti au fost compromise
#27.11.2024: a anunțat o serie de inovații în domeniul inteligenței artificiale și al securității cibernetice, menite să sprijine clienții Microsoft
boxplot(date_actiuni$rentabilitate_sp)$out

