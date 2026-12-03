##### ORNEKVERI 1 için######
#########Paketlerin RStudio programina yüklenmesi
install.packages("moments")

######Paketlerin Rstudio programina çagrilmasi
library(moments)
library(ggplot2)
library(ggcorrplot)
library(GGally)
library(dplyr)
library(ggExtra)
###############verinin yüklenmesi
veri=read.table(file.choose(), header=F, sep="\t")
head(veri,3)
class(veri)

veri1=(veri[,1])
veri1
class(veri1)

############### Özet istatistiklerinin elde edilmesi
sort(veri1) ###verinin küçükten büyüge siralanmasi 
sort(veri1, decreasing=T) ### verinin büyükten küçüge siralanmasi
mean(veri1)  ### ortalama
median(veri1)   ### ortanca
quantile(veri1, c(0.25,0.5,0.75))    ####çeyrek degerler
quantile(veri1, type=9)  ## spss ile ayni sonucu verir
summary(veri1)  ##### özet istatistikler
var(veri1)    #### varyans
sd(veri1)    ### standart sapma

skewness(veri1)    #### çarpiklik
kurtosis(veri1)   #### basiklik
anscombe.test(veri1)   ### basiklik testi
agostino.test(veri1)   ### çarpiklik testi

a=table(veri1)
print(a)

install.packages("fBasics")
library(fBasics)

#H0:Verilerin dağılımı ile normal dağılım arasında fark yoktur.

ks.test(veri1,"pnorm",mean(veri1),sd(veri1))
?ks.test

install.packages("nortest")
library(nortest)
lillie.test(veri1)

shapiro.test(veri1)

t.test(veri1,alternative="two.sided",mu=8,conf.level=0.99)


############### Veriyi görsellestirme
######Histogram Grafigi
hist(veri1, main=" Veri1 için Histogram grafigi", ylab="veri1", col="gray")

#Normal dagilim egrisi ekleme
hist(veri1, main="Veri1 için histogram grafigi",  xlab=" veri1", ylab=" probability",freq=F)
curve(dnorm(x, mean(veri1),sd(veri1)), col="blue", add=T)

############# qqplot
qqnorm(veri1, pch = 1,lwd=2) 
qqline(veri1, col = "black", lwd = 2)


############ Box-plot grafigi
boxplot(veri, main="Veri1 için kutu çizgi grafigi", horizontal = TRUE)

###ORNEKVERI-2 için###


a=read.csv("Desktop/UN1/5th-semester/IST377_Non_par/11w(30.11-06.12)/R Uygulama 1/ornekveri2.csv", header=T, sep=";")
attach(a)
a

#veride manuel düzenleme yapılabilir:
fix(a)

mean(a$Gelir)
class(a)

veri=(a[,1]) 
veri
class(veri)
str(veri)
summary(veri)



library(DescTools)
Skew(veri)
Kurt(veri)
hist(veri)

shapiro.test(veri)

library(nortest)
lillie.test(veri)

library(fBasics)
ks.test(veri,"pnorm",mean(veri),sd(veri))

library(DescTools)
SignTest(x=veri,mu=25000,alternative="two.sided")

###ORNEKVERI-3 için###

a=read.table(file.choose())
attach(a)
a


class(a)
class(V1)

mean(V1)

summary(V1)

library(DescTools)
Skew(V1)
Kurt(V1)
hist(V1)

shapiro.test(V1)

library(nortest)
lillie.test(V1)
ad.test(V1)

library(stats)
wilcox.test(x=V1,mu=20,alternative="two.sided",exact=TRUE)
