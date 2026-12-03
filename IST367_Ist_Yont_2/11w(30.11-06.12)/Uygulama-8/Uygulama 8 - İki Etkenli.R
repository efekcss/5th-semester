# Veri seti
muzik <- factor(rep(c("I", "II"), each = 15)) # 15 gözlem (3 faaliyet x 5 tekrar)
faaliyet <- factor(rep(rep(c("I", "II", "III"), each = 5), 2))

puan <- c(
  # Müzik I
  10,11,13,15,12,   # Faaliyet I
  23,19,22,27,25,   # Faaliyet II
  8,7,11,9,10,      # Faaliyet III
  
  # Müzik II
  21,17,18,16,15,   # Faaliyet I
  25,20,24,21,27,   # Faaliyet II
  7,10,11,8,9       # Faaliyet III
)

veri <- data.frame(muzik, faaliyet, puan)
veri

# Normallik Varsayımı
by(veri$puan, veri[,c("muzik","faaliyet")], shapiro.test)

# Varyansların Homojenliği Varsayımı
library(car)
leveneTest(puan ~ muzik * faaliyet, data = veri)

# 1.1. Müzik ve Faaliyetin Sabit Etkili Olduğu Durum

model_sabit <- aov(puan ~ muzik * faaliyet, data = veri)
summary(model_sabit)

aggregate(puan ~ muzik, data = veri, FUN = mean)

# Faaliyet Değişkeni İçin PostHoc Testleri
library(agricolae)
lsd_sonuc <- LSD.test(model_sabit, "faaliyet", p.adj = "none")
lsd_sonuc$groups

snk_sonuc <- SNK.test(model_sabit, "faaliyet")
snk_sonuc$groups

# Etkileşim Etkisi İçin PostHoc Testi
veri$interaction <- interaction(veri$muzik, veri$faaliyet) # Etkileşim faktörünü oluştur

model_int <- aov(puan ~ interaction, data = veri) # Etkileşim için ANOVA modeli
summary(model_int)

lsd_interaction <- LSD.test(model_int, "interaction", p.adj = "none")
lsd_interaction$groups  


# Ana Etki Grafikleri
par(mfrow = c(1, 2))

# --- 1) Müzik için Ana Etki Grafiği ---
mean_muzik <- tapply(veri$puan, veri$muzik, mean)
x_muzik <- 1:length(mean_muzik)

g1 <- plot(
  x = x_muzik,
  y = mean_muzik,
  type = "b",
  pch  = 16,
  col  = "blue",
  lwd  = 2,
  xaxt = "n",
  xlab = "müzik",
  ylab = "Mean of puan",
  main = "Main Effect Plot (müzik)"
)
axis(1, at = x_muzik, labels = levels(veri$muzik))
abline(h = mean(mean_muzik), lty = 2)


# --- 2) Faaliyet için Ana Etki Grafiği ---
mean_faaliyet <- tapply(veri$puan, veri$faaliyet, mean)
x_faaliyet <- 1:length(mean_faaliyet)

g2 <- plot(
  x = x_faaliyet,
  y = mean_faaliyet,
  type = "b",
  pch  = 16,
  col  = "red",
  lwd  = 2,
  xaxt = "n",
  xlab = "faaliyet",
  ylab = "Mean of puan",
  main = "Main Effect Plot (faaliyet)"
)
axis(1, at = x_faaliyet, labels = levels(veri$faaliyet))
abline(h = mean(mean_faaliyet), lty = 2)


# Etkileşim Grafikleri

# --- 1) Faaliyet * Müzik için Etkileşim Grafiği ---
g3 <- interaction.plot(
  x.factor = veri$faaliyet,
  trace.factor = veri$muzik,
  response = veri$puan,
  type = "b",
  pch = c(16, 17),
  col = c("blue", "red"),
  lwd = 2,
  xlab = "faaliyet",
  ylab = "Mean of puan",
  trace.label = "müzik",
  main = "Interaction Plot (faaliyet * müzik)"
)


# --- 2) Müzik * Faaliyet için Etkileşim Grafiği ---
g4 <- interaction.plot(
  x.factor = veri$muzik,
  trace.factor = veri$faaliyet,
  response = veri$puan,
  type = "b",
  pch = c(16, 15, 17),
  col = c("blue", "red", "darkgreen"),
  lwd = 2,
  xlab = "müzik",
  ylab = "Mean of puan",
  trace.label = "faaliyet",
  main = "Interaction Plot (müzik * faaliyet)"
)

par(mfrow = c(1, 1))


# 1.2. Müzik ve Faaliyetin Rasgele Etkili Olduğu Durum
library(lme4)
library(lmerTest)

model_random <- lmer(puan ~ 1 + (1|muzik) + (1|faaliyet) + (1|muzik:faaliyet), data = veri)
summary(model_random)

# 1.3. Müziğin Sabit ve Faaliyetin Rasgele Etkili Olduğu Durum (Karışık Etkili Model)
library(lme4)
library(lmerTest)

model_mixed <- lmer(
  puan ~ muzik + (1 | faaliyet) + (1 | muzik:faaliyet),
  data = veri
)
summary(model_mixed)

