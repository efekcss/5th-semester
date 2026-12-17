# UYGULAMA 1,2 - SORU 1 #

# Veri Girişi
okuyarak <- c(77, 91, 81, 84, 88, 69, 68, 76, 87, 78, 85, 82, 80, 83, 90)
dinleyerek <- c(72, 76, 80, 82, 74, 67, 87, 81, 79, 79, 68, 77, 83, 88, 84)
yazarak <- c(57, 69, 66, 74, 81, 92, 78, 79, 80, 69, 59, 60, 74, 76, 84)

veri <- data.frame(
  not = c(okuyarak, dinleyerek, yazarak),
  metod = factor(rep(c("Okuyarak", "Dinleyerek", "Yazarak"), each = 15))
)

veri

# Normallik Varsayımının İncelenmesi
by(veri$not, veri$metod, shapiro.test)

# Varyansların Homojenliği Varsayımının İncelenmesi
library(car)

leveneTest(not ~ metod, data = veri, center=mean)

# Gruplar Arası Farkın Test Edilmesi
anova_model <- aov(not ~ metod, data = veri)
summary(anova_model)

# Çoklu Karşılaştırma Testlerinin Uygulanması
library(agricolae)

lsd_sonuc <- LSD.test(anova_model, "metod", p.adj = "none")
lsd_sonuc

snk_sonuc <- SNK.test(anova_model, "metod")
snk_sonuc


# UYGULAMA 1,2 - SORU 2 #

# Veri Girişi
placebo <- c(98.3, 98.7, 98.1, 99.9, 96.2, 98.6)
aspirin <- c(96.0, 96.6, 95.3, 98.1, 94.6, 96.6)
anacin <- c(97.2, 97.4, 96.9, 97.8, 94.0, 97.0)
tylenol <- c(95.1, 95.7, 94.4, 97.2, 93.7, 95.7)
bufferin <- c(96.1, 96.5, 95.4, 98.2, 94.5, 96.5)

veri_ilac <- data.frame(
  sicaklik = c(placebo, aspirin, anacin, tylenol, bufferin),
  ilac = factor(rep(
    c("Placebo", "Aspirin", "Anacin", "Tylenol", "Bufferin"),
    each = 6
  ))
)

veri_ilac

# Normallik Varsayımının İncelenmesi
by(veri_ilac$sicaklik, veri_ilac$ilac, shapiro.test)

# Anacin Grubu için Logaritmik Dönüşüm Yapılması
log_anacin <- log(anacin)

shapiro.test(log_anacin)

# Anacin Grubu için Ayrıkı Değer İncelemesi
boxplot(anacin, main = "Anacin",ylab = "Sıcaklık (°F)", col = "khaki")

boxplot.stats(anacin)$out

anacin_no_out <- anacin[-5]

shapiro.test(anacin_no_out)

# Güncel Veri
veri_ilac_guncel <- data.frame(
  sicaklik = c(placebo, aspirin, anacin_no_out, tylenol, bufferin),
  ilac = factor(c(
    rep("Placebo", length(placebo)),
    rep("Aspirin", length(aspirin)),
    rep("Anacin", length(anacin_no_out)),
    rep("Tylenol", length(tylenol)),
    rep("Bufferin", length(bufferin))
  ))
)

veri_ilac_guncel

table(veri_ilac_guncel$ilac)

# Varyansların Homojenliği Varsayımının İncelenmesi
leveneTest(sicaklik ~ ilac, data = veri_ilac_guncel, center=mean)


veri_ilac_guncel$ilac <- relevel(veri_ilac_guncel$ilac, ref = "Placebo") # placebo grubunun belirlenmesi


# Gruplar Arası Farkın Test Edilmesi
anova_ilac <- aov(sicaklik ~ ilac, data = veri_ilac_guncel)
summary(anova_ilac)

# Çoklu Karşılaştırma Testinin Uygulanması (Dunnet Testi)
library(multcomp)

dunnett_ilac <- glht(anova_ilac, linfct = mcp(ilac = "Dunnett"))
summary(dunnett_ilac)


# UYGULAMA 1,2 - SORU 3 #

# Veri Girişi
diyet1 <- c(5.32, 5.64, 7.86, 6.02, 4.69, 6.56, 6.88, 6.91, 6.89)
diyet2 <- c(7.19, 7.61, 7.33, 10.80, 7.67, 7.86, 5.86, 11.29, 6.08)
diyet3 <- c(6.86, 8.31, 12.50, 8.38, 5.13, 7.41, 5.53, 4.18, 5.94)
diyet4 <- c(8.42, 6.86, 8.31, 6.88, 8.38, 7.13, 7.41, 7.82, 7.86)
diyet5 <- c(6.85, 4.68, 5.27, 5.28, 5.85, 5.98, 6.74, 4.66, 6.74)
diyet6 <- c(6.72, 5.79, 6.04, 8.01, 8.29, 6.64, 7.85, 7.32, 7.22)

veri_diyet <- data.frame(
  kilo = c(diyet1, diyet2, diyet3, diyet4, diyet5, diyet6),
  diyet = factor(rep(
    c("Diyet1", "Diyet2", "Diyet3", "Diyet4", "Diyet5", "Diyet6"),
    each = 9
  ))
)

veri_diyet

# Normallik Varsayımının İncelenmesi
by(veri_diyet$kilo, veri_diyet$diyet, shapiro.test)

# Varyansların Homojenliği Varsayımının İncelenmesi
leveneTest(kilo ~ diyet, data = veri_diyet, center=mean)

# Welch ANOVA
oneway.test(kilo ~ diyet,
            data = veri_diyet,
            var.equal = FALSE)

# Çoklu Karşılaştırma Testinin Uygulanması (Tamhane T2 Testi)
library(PMCMRplus)

tamhane_sonuc <- tamhaneT2Test(kilo ~ diyet, data = veri_diyet)
tamhane_sonuc


# UYGULAMA 3 - SORU 1 #

# Veri Girişi
firin1 <- c(350, 350, 346, 349, 344, 345)
firin2 <- c(357, 356, 355, 350, 352, 355)
firin3 <- c(341, 344, 344, 345, 341, 340)
firin4 <- c(349, 350, 350, 351, 351, 353)
firin5 <- c(358, 363, 356, 360, 359, 355)

veri_ekmek <- data.frame(
  agirlik = c(firin1, firin2, firin3, firin4, firin5),
  firin = factor(rep(
    c("Firin1", "Firin2", "Firin3", "Firin4", "Firin5"),
    each = 6
  ))
)

veri_ekmek

# Normallik Varsayımının İncelenmesi
by(veri_ekmek$agirlik, veri_ekmek$firin, shapiro.test)

# Varyansların Homojenliği Varsayımının İncelenmesi
bartlett.test(agirlik ~ firin, data = veri_ekmek)

# Gruplar Arası Farkın Test Edilmesi
anova_ekmek <- aov(agirlik ~ firin, data = veri_ekmek)
summary(anova_ekmek)

# Varyans Bileşenlerinin Hesaplanması
library(lme4)

model_random <- lmer(agirlik ~ 1 + (1 | firin), data = veri_ekmek)
summary(model_random)


# UYGULAMA 4 - SORU 1 #

# Veri Girişi
veri <- data.frame(
  ogrenci = factor(1:8),
  hafta1 = c(80, 82, 93, 78, 81, 79, 88, 96),
  gun15  = c(78, 83, 87, 77, 80, 74, 90, 90),
  ay1    = c(75, 80, 84, 70, 77, 70, 86, 81)
)

# Long formata çevirme
veri_long <- reshape(
  veri,
  varying = c("hafta1", "gun15", "ay1"),
  v.names = "puan",
  timevar = "zaman",
  times = c("1.hafta", "15.gün", "1.ay"),
  idvar = "ogrenci",
  direction = "long"
)

veri_long$zaman <- factor(veri_long$zaman)

# Normallik Varsayımının İncelenmesi
by(veri_long$puan, veri_long$zaman, shapiro.test)

# Küresellik Varsayımının İncelenmesi + Tekrarlı Ölçümlü ANOVA
library(ez)

ezANOVA(
  data = veri_long,
  dv = puan,
  wid = ogrenci,
  within = zaman,
  detailed = TRUE
)

# İkili Karşılaştırmaların İncelenmesi
library(emmeans)

# Tekrarlı Ölçüm ANOVA Modeli
model_rm <- aov(
  puan ~ zaman + Error(ogrenci/zaman),
  data = veri_long
)

# İkili Karşılaştırmalar
emmeans(model_rm, pairwise ~ zaman, adjust = "bonferroni")


# UYGULAMA 5 - SORU 1 #

# Veri Girişi
veri_tutkal <- data.frame(
  kaplama = factor(rep(
    c("Kayin", "Cam", "Goknar", "Kavak", "Ladin", "Karagoz"),
    each = 4
  )),
  tutkal = factor(rep(
    c("A", "B", "C", "D"),
    times = 6
  )),
  dayaniklilik = c(
    0.5, 0.7, 0.9, 0.8,   # Kayin
    0.3, 0.8, 1.1, 0.8,   # Cam
    0.4, 0.9, 0.8, 0.9,   # Goknar
    0.6, 0.8, 1.2, 1.2,   # Kavak
    0.3, 0.7, 0.9, 0.9,   # Ladin
    0.4, 0.6, 0.7, 0.3    # Karagoz
  )
)

veri_tutkal

# Normallik Varsayımının İncelenmesi
by(veri_tutkal$dayaniklilik,
   veri_tutkal$tutkal,
   shapiro.test)

# Varyansların Homojenliği Varsayımının İncelenmesi
library(car)

leveneTest(dayaniklilik ~ tutkal, data = veri_tutkal, center = mean)


### Deneme ve Blokların Sabit (Özel) Seçimli Olduğu Durum
anova_sabit <- aov(dayaniklilik ~ tutkal + kaplama, data = veri_tutkal)
summary(anova_sabit)

# Denemeler (Tutkallar) Arası Fark Kontrolü
library(agricolae)

snk_tutkal <- SNK.test(anova_sabit, "tutkal")
snk_tutkal

# Bloklar (Kaplamalar) Arası Fark Kontrolü
snk_kaplama <- SNK.test(anova_sabit, "kaplama")
snk_kaplama


### Deneme ve Blokların Rasgele Seçimli Olduğu Durum
library(EMSaov)

model_rasgele <- EMSanova(
  dayaniklilik ~ tutkal + kaplama,
  data = veri_tutkal,
  type = c("R", "R"),
  approximate = TRUE
)

model_rasgele

# Varyans Bileşenlerinin Hesaplanması
library(lme4)
library(lmerTest)

model_rasgele2 <- lmer(
  dayaniklilik ~ 1 +
    (1 | tutkal) +
    (1 | kaplama),
  data = veri_tutkal,
  REML = TRUE
)

summary(model_rasgele2)


### Denemelerin Sabit, Blokların Rasgele Seçimli Olduğu Durum
model_karma <- EMSanova(
  dayaniklilik ~ tutkal + kaplama,
  data = veri_tutkal,
  type = c("F", "R"),
  approximate = TRUE
)

model_karma

# Rasgele Etkili Değişken (Kaplama) için Varyans Bileşeninin Hesaplanması
model_karma2 <- lmer(
  dayaniklilik ~ tutkal + (1 | kaplama),
  data = veri_tutkal,
  REML = TRUE
)

summary(model_karma2)


# UYGULAMA 7 - SORU 1 #

# Veri Girişi
veri_latin <- data.frame(
  aile = factor(rep(1:5, each = 5)),
  yas = factor(rep(c("I", "II", "III", "IV", "V"), times = 5)),
  yontem = factor(c(
    "E","D","A","C","B",
    "B","E","D","A","C",
    "C","B","E","D","A",
    "A","C","B","E","D",
    "D","A","C","B","E"
  )),
  puan = c(
    17,26,25,15,18,
    19,20,26,24,14,
    15,18,21,28,26,
    28,16,19,25,30,
    30,28,18,20,20
  )
)

veri_latin

# Normallik Varsayımının İncelenmesi
by(veri_latin$puan,
   veri_latin$yontem,
   shapiro.test)

# Varyansların Homojenliği Varsayımının İncelenmesi
leveneTest(puan ~ yontem, data = veri_latin, center = mean)

# Latin Kare ANOVA
latin_anova <- aov(puan ~ yontem + aile + yas, data = veri_latin)
summary(latin_anova)

# Yöntemler Arası Çoklu Karşılaştırma Testi
snk_yontem <- SNK.test(latin_anova, "yontem")
snk_yontem$groups

# Aile Yapıları Arası Çoklu Karşılaştırma Testi
snk_aile <- SNK.test(latin_anova, "aile")
snk_aile$groups


