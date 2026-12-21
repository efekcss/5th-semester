# Burası scratch dosyası kontrol etmek istediğim kod parçaları için 

# Kullanılıcak değişkenler için verinin kontrolü:
library(dplyr)
library(tidyr)

df <- read.csv("who_health_panel.csv", na.strings = c("", "NA"))

# 1. Yıllara göre aday değişkenlerin doluluk oranı (%)
adaylar <- c("life_expectancy", "healthy_life_expectancy", "health_adjusted_years_lost",
             "under5_mortality_per_1000", "infant_mortality_per_1000",
             "obesity_pct", "diabetes_pct", "health_spend_pct_gdp",
             "dtp3_coverage_pct", "tb_incidence_per_100k", "drinking_water_pct",
             "doctors_per_10k", "health_spend_class", "child_mortality_class")

doluluk_yil <- df |>
  group_by(year) |>
  summarise(n_ulke = n(),
            across(all_of(adaylar), ~ round(mean(!is.na(.)) * 100, 1))) |>
  arrange(desc(year))

print(doluluk_yil, n = 26)

# 2. Seçeceğin tek kesit yılında (ör. 2021) çapraz hücre sayıları
y_sec <- 2021  # Yukarıdaki tabloya göre en dolu güncel yılla değiştir
df |>
  filter(year == y_sec) |>
  count(who_region, health_spend_class) |>
  pivot_wider(names_from = health_spend_class, values_from = n, values_fill = 0)

df |>
  filter(year == y_sec) |>
  count(continent, health_spend_class) |>
  pivot_wider(names_from = health_spend_class, values_from = n, values_fill = 0)

# 3. Tekrarlı Ölçümlü ANOVA için tam gözlemli ülke sayısı (ör. 2005, 2010, 2015, 2020)
yillar <- c(2005, 2010, 2015, 2020)
df |>
  filter(year %in% yillar, !is.na(obesity_pct), !is.na(who_region)) |>
  group_by(country_code, who_region) |>
  filter(n() == length(yillar)) |>
  ungroup() |>
  distinct(country_code, who_region) |>
  count(who_region)