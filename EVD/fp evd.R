setwd("C:/Users/user/Downloads")
library(readxl)
library(outliers)
library(car)
library(dplyr)
data1 = read_xlsx("data gabungan (oktober 2025).xlsx")
summary(data1)

data1

unique(data1$Kepulauan)

model = lm(`NTP Petani`~`Kepulauan`+`Inflasi`, data=data1)
summary(model)


q1 <- quantile(data1$`IT Petani`, 0.25,na.rm = TRUE)
q3 <- quantile(data1$`IT Petani`, 0.75, na.rm = TRUE)
iqr <- q3-q1
lower <- q1 - (iqr*1.5)
upper <- q3 + (iqr*1.5)
data1 <- data1 %>%
  filter(`IT Petani` <= upper & `IT Petani` >= lower)

q1 <- quantile(data1$`IB Petani`, 0.25,na.rm = TRUE)
q3 <- quantile(data1$`IB Petani`, 0.75, na.rm = TRUE)
iqr <- q3-q1
lower <- q1 - (iqr*1.5)
upper <- q3 + (iqr*1.5)
data1 <- data1 %>%
  filter(`IB Petani` <= upper & `IB Petani` >= lower)

q1 <- quantile(data1$`Inflasi`, 0.25,na.rm = TRUE)
q3 <- quantile(data1$`Inflasi`, 0.75, na.rm = TRUE)
iqr <- q3-q1
lower <- q1 - (iqr*1.5)
upper <- q3 + (iqr*1.5)
data1 <- data1 %>%
  filter(`Inflasi` <= upper & `Inflasi` >= lower)

q1 <- quantile(data1$`NTP Petani`, 0.25,na.rm = TRUE)
q3 <- quantile(data1$`NTP Petani`, 0.75, na.rm = TRUE)
iqr <- q3-q1
lower <- q1 - (iqr*1.5)
upper <- q3 + (iqr*1.5)
data1 <- data1 %>%
  filter(`NTP Petani` <= upper & `NTP Petani` >= lower)

boxplot(data1$`NTP Petani`, main = "boxplot NTP Petani", col = "firebrick3")
boxplot(data1$`IT Petani`, main = "Boxplot IT Petani", col = "gold")
boxplot(data1$`IB Petani`, main = "Boxplot IB Petani", col = "deepskyblue")
boxplot(data1$Inflasi, main = "Boxplot Inflasi", col = "green3")

demo("colors")

showCols1()

par(mfrow = c(1, 1))



plot(data1$`NTP Petani`~data1$`IT Petani`)
abline(lm(`NTP Petani` ~ `IT Petani`, data=data1), col="red")
plot(data1$`NTP Petani`~ data1$`IB Petani`)
abline(lm(`NTP Petani` ~ I(`IB Petani`^2), data=data1), col="red")
plot(data1$`NTP Petani`~data1$`Inflasi`)
abline(lm(`NTP Petani` ~ Inflasi, data=data1), col="red")

which(data1$`IT Petani` < (130) & data1$Kepulauan == "Jawa")
which(data1$`IT Petani` > (125) & data1$Kepulauan == "Kawasan_Timur")

data1 <- data1[-17,]

# Leverage
hat <- hatvalues(model)
# Studentized residuals
student_resid <- rstudent(model)
# Cook's distance
cooks <- cooks.distance(model)

# Gabungkan dalam satu data frame
influence_data <- data.frame(
  car = rownames(data1),
  leverage = hat,
  student_resid = student_resid,
  cooks_distance = cooks
)
# Lihat beberapa observasi teratas

influence_data[order(-influence_data$cooks_distance),]

data1

#uji linearitas
library(lmtest)
resettest(model)
#jika p-value < a
#tolak H0 (tidal memiliki hubungan linear)

#uji normalitas
#uji andersson-darling
library(nortest)
ad.test(residuals(model))

#uji kolmogorov
resid_std <- scale(residuals(model))
ks.test(resid_std, "pnorm")
#jika p-value < a
#tolak H0 (tidak berdistribusi normal)

#uji multikolineritas
library(car)
vif(model)
#jika vif setiap variabel > 10
#tolak H0 (terdapat multikolineritas)

#uji heteroskedastisitas
#uji breusch-pagan
library(lmtest)
bptest(model)
#jika p-value < a
#tolak H0 (terdapat heteroskedasisitas)

#uji autokorelasi
library(lmtest)
dwtest(model)

shapiro.test(residuals(model))