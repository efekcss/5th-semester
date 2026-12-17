# =============================================================
# İST347 Dönem Ödevi — Veri hazırlama kodu
# Grup no: 14
# -------------------------------------------------------------
# Bu dosya hem rapor.qmd hem sunum.qmd tarafından
#   source("hazirlik.R")
# ile çalıştırılır. Böylece rapor ve sunum AYNI veriyi kullanır.
#
# Kurallar:
#  - install.packages() bu dosyaya YAZILMAZ (paketleri konsolda bir kez kurun).
#  - Mutlak dosya yolu (C:/Users/...) KULLANILMAZ.
#  - Sonunda analizde kullanacağınız veri `veri` adlı nesnede olmalıdır.
# =============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(car)
  library(rstatix)
  library(patchwork)
})

# 1) Veriyi yükleyin ---------------------------------------------
# ÖRNEK: Şablonun çalışması için geçici olarak ToothGrowth verisi yüklenmiştir.
# Bu satırı veri_havuzu.html'deki KENDİ veri setinizin yükleme koduyla değiştirin.

data(CPS1985, package = "AER") #verimizi çağırmış olduk
ham_veri <- CPS1985 #veriyi değişkene tanımladık

# 2) Değişkenleri seçin, adlandırın, faktörlere çevirin -------------

# NOT: ethnicity ve region analizimizde kullanılmadığından çıkarılmıştır
# Araştırma sorularımız kapsamında yer almadıkları için ethnicity ve region 
# diğer değişkenler orijinal adları ve faktör düzeyleriyle korunmuştur.

veri <- ham_veri |>
  select(
    wage, education, experience, age,
    gender, union, married, sector, occupation
  )

# 3) Yeni değişken(ler) türetin -----------------------------------
# ör. veri <- veri |> mutate(yeni = case_when(...))

veri <- veri |>
  mutate(
    education_level = factor(
      case_when(
        education < 12  ~ "Below High School",
        education == 12 ~ "High School",
        education > 12  ~ "Some College"
      ),
      levels = c("Below High School", "High School", "Some College"),
      ordered = TRUE
    )
  )

# 4) Eksik değerler -----------------------------------------------
# Eksik değerleri raporda sayın; burada nasıl ele aldığınızı uygulayın.
# ör. veri <- veri |> filter(!is.na(degisken))

#CPS1985 veri setinde eksik gözlem (NA) bulunmadığı için filtreleme/atama
#işlemi yapılmamıştır (kontrolü Raporda Bölüm 2'de gösterilmektedir).

# 5) Rapor ve sunumda ortak kullanılacak ayarlar -------------------
theme_set(theme_minimal(base_size = 12))
