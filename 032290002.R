# Gerekli paketleri yükle
library(ggplot2)
library(broom)
library(modeldata)  # ames veri seti için
library(rsample)
data(ames)


# Eğitim verisini oluşturma
set.seed(123)
ames_split <- initial_split(ames, prop = 0.75)
ames_train <- training(ames_split)


# Basit lineer regresyon modeli
model <- lm(Sale_Price ~ Gr_Liv_Area, data = ames_train)


# Model özeti
summary(model)



# Regresyon doğrusu
ggplot(ames_train, aes(x = Gr_Liv_Area, y = Sale_Price)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", color = "blue") +
  labs(title = "Gr_Liv_Area vs Sale_Price",
       x = "Yaşanabilir Alan (sqft)",
       y = "Satış Fiyatı (USD)")


# Artıkların görselleştirilmesi
model_aug <- augment(model)

ggplot(model_aug, aes(x = Gr_Liv_Area, y = .resid)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0, color = "red") +
  labs(title = "Artıkların Dağılımı",
       x = "Yaşanabilir Alan (sqft)",
       y = "Artık Değer")




# UYGULAMA 2
# Çoklu lineer regresyon modeli
model2 <- lm(Sale_Price ~ Gr_Liv_Area + Year_Built, data = ames_train)


# Modelin özeti
summary(model2)


# Gerekli paket
library(caret)


# 10-katlı çapraz doğrulama ayarı
control <- trainControl(method = "cv", number = 10)


# Modeli eğitme
set.seed(123)
cv_model2 <- train(Sale_Price ~ Gr_Liv_Area + Year_Built,
                   data = ames_train,
                   method = "lm",
                   trControl = control)


# CV sonuçları
cv_model2$results



# Model 1 ve Model 2 artıklarını çıkar
library(broom)
library(dplyr)



# augment ile genişlet
model1_aug <- augment(model)     # Görev 1 modeli
model2_aug <- augment(model2)    # Yeni çoklu model


# Karşılaştırma grafiği: Artıkların yayılımı
library(ggplot2)


ggplot() +
  geom_point(data = model1_aug, aes(x = Gr_Liv_Area, y = .resid), color = "red", alpha = 0.4) +
  geom_point(data = model2_aug, aes(x = Gr_Liv_Area, y = .resid), color = "blue", alpha = 0.4) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Model1 vs Model2: Artıkların Karşılaştırması",
       x = "Yaşanabilir Alan (sqft)",
       y = "Artık Değer") +
  theme_minimal()





# UYGULAMA 3
# Gerekli paketler
library(tidyverse)


# Veriyi okuma
house_data <- read_csv("train.csv")


# Eksik verileri kontrol etme
colSums(is.na(house_data))



library(caret)
library(pls)



# Sayısal değişkenleri seçme (eksik verileri eleme)
house_data_clean <- house_data %>%
  select_if(is.numeric) %>%
  drop_na()


# Giriş/çıkış değişkenlerini ayır
x <- house_data_clean %>% select(-SalePrice)
y <- house_data_clean$SalePrice


# 10-katlı CV ile PLS modeli eğitimi
set.seed(123)
control <- trainControl(method = "cv", number = 10)


pls_model <- train(
  x = x,
  y = y,
  method = "pls",
  trControl = control,
  tuneLength = 30  # ncomp = 1:30
)


# En iyi sonuçlar
best_ncomp <- pls_model$bestTune
pls_model$results %>% filter(ncomp == best_ncomp$ncomp)



library(pdp)


# En önemli değişkeni örnek olarak "OverallQual" varsayalım:
pdp_model <- partial(pls_model, pred.var = "OverallQual", train = x)

plotPartial(pdp_model)


save.image(file = "032290002.RData")


library(AmesHousing)
ames <- make_ames

house_prices <- read.csv("train.csv")
