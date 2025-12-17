setwd("D:/SEM 3/EVD")
library(readxl)
bin <- read.csv("data.csv")
dim(bin)
bin

colnames(bin)[colnames(bin) == "price"] <- "Harga"
colnames(bin)[colnames(bin) == "bedrooms"] <- "Kamar Tidur"
colnames(bin)[colnames(bin) == "bathrooms"] <- "Kamar Mandi"
colnames(bin)[colnames(bin) == "sqft_living"] <- "Luas Bangunan"
colnames(bin)[colnames(bin) == "sqft_lot"] <- "Luas Tanah"
colnames(bin)[colnames(bin) == "floors"] <- "Lantai"
colnames(bin)[colnames(bin) == "waterfront"] <- "Pemandangan Air"
colnames(bin)[colnames(bin) == "view"] <- "Pemandangan"
colnames(bin)[colnames(bin) == "condition"] <- "Kondisi"

with(bin, plot(`Kamar Tidur`, Harga, col = "darkred", 
               main = "Perbandingan harga rumah dengan jumlah kamar tidur"))
model <- lm(Harga~`Kamar Tidur`, data = bin)
abline(model, col = "darkblue", lwd = 2)

with(bin, plot(`Kamar Mandi`, Harga, col = "lightgreen", 
               main = "Perbandingan harga rumah dengan jumlah kamar mandi"))
model <- lm(Harga~`Kamar Mandi`, data = bin)
abline(model, col = "orange", lwd = 2)

with(bin, plot(`Luas Bangunan`, Harga, col = "darkred", 
               main = "Perbandingan harga rumah dengan luas bangunan"))
model <- lm(Harga~`Luas Bangunan`, data = bin)
abline(model, col = "darkblue", lwd = 2)

with(bin, plot(`Luas Tanah`, Harga, col = "lightgreen", main = "Perbandingan harga rumah dengan luas tanah"))
model <- lm(Harga~`Luas Tanah`, data = bin)
abline(model, col = "orange", lwd = 2)

with(bin, plot(`Lantai`, Harga, col = "darkred", main = "Perbandingan harga rumah dengan jumlah lantai"))
model <- lm(Harga~`Lantai`, data = bin)
abline(model, col = "darkblue", lwd = 2)

library(dplyr)
plotdata <- bin %>%
  group_by(`Pemandangan Air`) %>%
  summarize(mean_harga = mean(Harga))

library(ggplot2)
library(scales)
ggplot(plotdata,
       aes(x = factor(`Pemandangan Air`,
                      labels = c("tidak ada",
                                 "ada")),
           y = mean_harga)) +
  geom_bar(stat = "identity",
           fill = c("lightgreen","orange")) +
  scale_y_continuous(breaks = seq(0,1500000, 250000)) +
  labs(title = "Perbandingan harga rumah dengan adanya pemandangan air",
     x = "Pemandangan air",
     y = "Harga rumah")

plotdata <- bin %>%
  group_by(`Pemandangan`) %>%
  summarize(mean_harga = mean(Harga))

ggplot(plotdata,
       aes(x = factor(`Pemandangan`,
                      labels = c("sangat buruk",
                                 "buruk",
                                 "biasa",
                                 "bagus",
                                 "sangat bagus")),
           y = mean_harga)) +
  geom_bar(stat = "identity",
           fill = c("red","orange", "yellow", "green", "blue")) +
  scale_y_continuous(breaks = seq(0,1500000, 250000)) +
  labs(title = "Perbandingan harga rumah dengan pemandangan rumah",
       x = "Pemandangan",
       y = "Harga rumah")

plotdata <- bin %>%
  group_by(`Kondisi`) %>%
  summarize(mean_harga = mean(Harga))

ggplot(plotdata,
       aes(x = factor(`Kondisi`,
                      labels = c("sangat buruk",
                                 "buruk",
                                 "biasa",
                                 "bagus",
                                 "sangat bagus")),
           y = mean_harga)) +
  geom_bar(stat = "identity",
           fill = c("red","orange", "yellow", "green", "blue")) +
  scale_y_continuous(breaks = seq(0,1500000, 250000)) +
  labs(title = "Perbandingan harga rumah dengan kondisi rumah",
       x = "Kondisi",
       y = "Harga rumah")
