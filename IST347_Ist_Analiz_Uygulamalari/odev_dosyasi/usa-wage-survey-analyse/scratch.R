# Bu R dosyasını sketchbook gibi karalamalık kullanıcam junk kodlar burada olur

source("hazirlik.R")

anova_model <- aov(wage ~ sector, data = veri)
summary(anova_model)

veri |> count(occupation)

# base R ile
table(veri$occupation, useNA = "ifany")

levels(veri$occupation)
