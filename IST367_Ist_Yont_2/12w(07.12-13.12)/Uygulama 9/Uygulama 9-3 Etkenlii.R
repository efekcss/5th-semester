# Veri Girişi
zaman  <- c(
  rep(1, 32),  # 08:00
  rep(2, 32),  # 11:00
  rep(3, 32)   # 15:00
)

isi <- rep(rep(c(1,2), each=16), 3)

makine <- rep(rep(1:4, each=4), 6)

y <- c(
  # ---- 08:00 Isı 1 ----
  6,9,1,3,   7,9,5,5,   1,2,0,4,   6,6,7,3,
  # ---- 08:00 Isı 2 ----
  4,6,0,1,   6,5,3,4,  -1,0,0,1,   4,5,5,4,
  
  # ---- 11:00 Isı 1 ----
  6,3,1,-1,  8,7,4,8,   3,2,1,0,   7,9,11,6,
  # ---- 11:00 Isı 2 ----
  3,1,1,-2,  6,4,1,3,   2,0,-1,1,  9,4,6,3,
  
  # ---- 15:00 Isı 1 ----
  5,4,9,6,  10,11,6,4,  -1,2,6,1,  10,5,4,8,
  # ---- 15:00 Isı 2 ----
  6,0,3,7,   8,7,10,0,  0,-2,4,-4,  4,3,7,0
)

veri <- data.frame(zaman, isi, makine, y)
veri

# Etkenler tanimlanir, duzeyleri belirlenir.
veri$zaman <- as.factor(veri$zaman) 
veri$isi <- as.factor(veri$isi) 
veri$makine <- as.factor(veri$makine)

# Tanimlayici İstatistikler
aggregate(y ~ zaman, data = veri, function(x) c(mean = mean(x), sd = sd(x)))
aggregate(y ~ isi, data = veri, function(x) c(mean = mean(x), sd = sd(x)))
aggregate(y ~ makine, data = veri, function(x) c(mean = mean(x), sd = sd(x)))

aggregate(y ~ zaman+isi, data = veri, function(x) c(mean = mean(x), sd = sd(x)))
aggregate(y ~ zaman+makine, data = veri, function(x) c(mean = mean(x), sd = sd(x)))
aggregate(y ~ isi+makine, data = veri, function(x) c(mean = mean(x), sd = sd(x)))

aggregate(y ~ zaman+isi+makine, data = veri, function(x) c(mean = mean(x), sd = sd(x)))


# Ana Etki Grafikleri
library(gplots) 

par(mfrow = c(1, 3))
plotmeans(veri$y~veri$zaman, xlab="Zaman",ylab="Means", type="b") 

abline(h=c(mean(veri$y)), col= "blue", lty= 2)
plotmeans(veri$y~veri$isi, xlab="İsi",ylab="Means", type="b") 

abline(h=c(mean(veri$y)), col= "blue", lty= 2)
plotmeans(veri$y~veri$makine, xlab="Makine",ylab="Means", type="b") 

abline(h=c(mean(veri$y)), col= "blue", lty= 2)
mtext("Main effect Plots", side = 3, line = -3, outer = TRUE)
par(mfrow = c(1, 1))


# Etkilesim Grafikleri
par(mfrow = c(1,3))
interaction.plot(veri$zaman, veri$isi, veri$y, fun=mean, 
                 type="b", xlab="Zaman", ylab="Means", 
                 trace.lab="İsi",  pch=20, fixed=F) 

interaction.plot(veri$zaman, veri$makine, veri$y, fun=mean, 
                 type="b", xlab="Zaman", ylab="Means", 
                 trace.lab="Makine", pch=20, fixed=F) 

interaction.plot(veri$isi, veri$makine, veri$y, fun=mean, 
                 type="b", xlab="Isı", ylab="Means", 
                 trace.lab="Makine",  pch=20, fixed=F) 
par(mfrow = c(1, 1))


####################### VARSAYIMLAR ########################################

# Normallik Varsayımının Test Edilmesi
by(veri$y, veri[ ,c("zaman","isi","makine")], shapiro.test)


# Varyanslarin Homojenliği Varsayımının Test Edilmesi
grup <- factor(rep(c(1:24), each=4)) 
bartlett.test(veri$y~grup)

library(car)
leveneTest(y ~ zaman*isi*makine, data=veri)


###################OZEL SECIMLI MODEL#################
# 1.1. Zaman, Isı ve Makinenin Sabit Etkili Olduğu Durum
model_ozel <- aov(y ~ zaman*isi*makine, data=veri) 
anova(model_ozel)



#Coklu karsilastirma testleri
library(emmeans)
emmeans(model_ozel, pairwise ~ zaman)
emmeans(model_ozel, pairwise ~ isi)
emmeans(model_ozel, pairwise ~ makine)
emmeans(model_ozel, pairwise ~ zaman*isi)

# Makine Değişkeni için SNK Testi
library(agricolae)

SNK_test <- SNK.test(model_ozel, "makine", console = TRUE)
SNK_test$groups


###################KARMA MODEL#####################
# 1.2. Zamanın Sabit, Isı ve Makinenin Rasgele Etkili Olduğu Durum
library(EMSaov)

model_karma <- EMSanova(y ~ zaman*isi*makine, data=veri, 
                        type = c("F", "R", "R"), approximate = T)

model_karma 


# Varyans Bileşenlerinin Hesaplanması
s_isi       <- (model_karma[2,3]-model_karma[6,3])/(3*4*4)
s_makine      <- (model_karma[4,3]-model_karma[6,3])/(3*2*4)
s_zaman_makine  <- (model_karma[5,3] - model_karma[7,3]) / (2*4)
s_hata         <-  model_karma[8,3]

s_isi; s_makine; s_zaman_makine; s_hata 

