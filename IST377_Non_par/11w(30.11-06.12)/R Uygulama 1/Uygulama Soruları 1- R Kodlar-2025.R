                ###TEK ?RNEKLEM ISARET TESTI R KODLARI###

#SORU 1# 
install.packages("DescTools")
library(DescTools)
gun=c(32,65,27,34,66,40,36,52)
SignTest(x=gun,mu=30,alternative="greater")


#SORU 2# 
library(DescTools)
curume_suresi=c(110,85,43,60,47,30,150,80,48)
SignTest(x=curume_suresi,mu=100,alternative="less",conf.level=0.99)


#SORU 3# 
library(DescTools)
x=c(1.80,3.30,5.65,2.25,2.50,3.10,2.75,3.25,2.70,3.00)
SignTest(x=x,mu=3.5,alternative="two.sided")

#SORU 4# 
library(DescTools)
x=c(10,9,12,18,21,9,11,12,14,25,12,7,13,15,22,8,9,12,23,26,15,10,8,9,13,10)
SignTest(x=x,mu=20,alternative="less")


###TEK ?RNEKLEM WILCOXON ISARET SIRA SAYILARI TESTI###
#SORU 5#
install.packages("stats")
library(stats)
x=c(21,18,11,14,10,5,20,9,10,12)
wilcox.test(x,mu=17,alternative="less") 

#SORU 6#
library(stats)
gelir=c(1210,1196,1195,1220,1260,1245,1211,1244,1201,1279,1295,1310)
wilcox.test(gelir,mu=1200,alternative="greater")

#SORU 7#
library(stats)
x=c(99,100,90,94,135,108,111,119,104,127,109,117,126)
wilcox.test(x,mu=107,alternative="two.sided",exact=TRUE)

#SORU 8#
library(stats)
x=c(25,29,15,31,27,24,27,29,30,32,20,15,32,30,17,36,20,32,26,33,32,32,30,35,23,28,29,14)
wilcox.test(x,mu=30,alternative="greater",exact=FALSE)

###DIZI PARCALARI TESTI###

#SORU 9#
install.packages("tseries")
library(tseries)
a=c(105,108,116,119,80,92,96,142,145,96,98,115,122,136,127,65,69,72,141,146,133,98,96,122,129,160,65,69,72,141,146)
b=a-mean(a)
h=factor(sign(b))
runs.test(h)

#SORU 10#
library(tseries)
sicaklik=c(12,13,12,11,5,2,-1,2,-1,3,2,-6,-7,-7,-12,-9,6,7,10,6,1,1,3,7,-2,-6,6,5,2,1)
h=factor(sign(sicaklik))
runs.test(h,alternative="two.sided")

###KI-KARE UYUM IYILIGI TESTI###

#SORU 11#
library(stats)
n=200
gercek=c(44,64,48,23,12,5,2,1,1)
birlestirilmis_gercek=c(44,64,48,23,12,9)

x=0:8
x
pay=x*gercek
lambda=sum(pay)/n

pi=dpois(x,lambda)

birinci_kisim=pi[1:5]
ikinci_kisim=1-(sum(pi[1:5]))
birlestirilmis_olasilik=c(birinci_kisim,ikinci_kisim)
p=round((birlestirilmis_olasilik),3)

chisq.test(birlestirilmis_gercek,p=p)


###KOLMOGROV_SMIRNOV ve CRAMER-VON MISES UYUM IYILIGI TESTLERI###

#SORU 12#
install.packages("fBasics")
library(fBasics)
x=c(10.2,10.4,11.3,11.5,12.6,13,13.3,13.6,14.6,14.8)
ks.test(x,"punif",10,15)

#SORU 12#
install.packages("goftest")
library(goftest)
x=c(10.2,10.4,11.3,11.5,12.6,13,13.3,13.6,14.6,14.8)
cvm.test(x,"punif",10,15)


