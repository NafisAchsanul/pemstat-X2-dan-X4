library(readxl)
library(lmtest)
library(forecast)
library(tseries)

url <- "https://raw.githubusercontent.com/NafisAchsanul/pemstat-X2-dan-X4/main/data_deret_waktu.xlsx"
temp <- tempfile(fileext = ".xlsx")
download.file(
  url,
  destfile = temp,
  mode = "wb"
)
df <- read_excel(temp)
head(df)

#x2
z2 <- df$X2
head(z2)
plot(z2, type = "l", main = "Data simulasi X2")

# Uji stasioneritas (H0: tidak stasioner)
adf.test(z2)          # jika p-value > 0.05, perlu diferensiasi
z2_diff <- diff(z2)
adf.test(z2_diff)     # p-value < 0.05 berarti sudah stasioner (d = 1)
plot(z2_diff, type = "l", main = "X2 setelah diferensiasi")

acf(z2_diff)          # terpotong di lag 1
pacf(z2_diff)         # mengecil bertahap, sehingga MA(1)

model2 <- Arima(z2, order = c(0, 1, 1))
summary(model2)
coeftest(model2)                  # p-value < 0.05: parameter signifikan
checkresiduals(model2)            # p-value > 0.05: residual white noise
shapiro.test(residuals(model2))   # p-value > 0.05: residual normal

plot(forecast(model2, h = 10), main = "Peramalan X2")

#X4
z4 <- df$X4
head(z4)
plot(z4, type = "l", main = "Data simulasi X4")

adf.test(z4)          # p-value < 0.05 berarti stasioner (d = 0)

acf(z4)               # signifikan di lag 1
pacf(z4)              # signifikan di lag 1, jadi bandingkan beberapa model

ar1 <- Arima(z4, order = c(1, 0, 0), include.mean = FALSE)
ma1 <- Arima(z4, order = c(0, 0, 1), include.mean = FALSE)
ma2 <- Arima(z4, order = c(0, 0, 2), include.mean = FALSE)
AIC(ar1, ma1, ma2)    # pilih AIC terkecil

model4 <- ma2
summary(model4)
coeftest(model4)
checkresiduals(model4)
shapiro.test(residuals(model4))

plot(forecast(model4, h = 10), main = "Peramalan X4")
