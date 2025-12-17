setwd("D:/SEM 3/EVD")
library(readxl)
bin <- read.csv("housing_price_dataset.csv")
dim(bin)
bin

colnames(bin)[colnames(bin) == "SquareFeet"] <- "Luas"
colnames(bin)[colnames(bin) == "Price"] <- "Harga"
colnames(bin)[colnames(bin) == "Bathrooms"] <- "Kamar Mandi"
colnames(bin)[colnames(bin) == "Neighborhood"] <- "Lingkungan"
colnames(bin)[colnames(bin) == "YearBuilt"] <- "Tahun"
colnames(bin)[colnames(bin) == "Bedrooms"] <- "Kamar Tidur"

with(bin, plot(Luas, Harga, col = "cyan", main = "Perbandingan harga rumah dengan luas rumah"))
model <- lm(Harga~Luas, data = bin)
abline(model, col = "yellow", lwd = 2)

library(ggplot2)
ggplot(data = bin, aes(x=Luas, y=Harga)) +
  geom_point(size=2, color = "cyan") + labs(title = "Perbandingan harga rumah dengan luas rumah") +
  geom_smooth(method = "lm", se = FALSE, color = "yellow", linewidth = 1.2) +
  theme(axis.text = element_text(size = 8),
        axis.title = element_text(size = 12),
        plot.title = element_text(size = 15, face="bold"))

boxplot(Harga ~ `Kamar Tidur`, data = bin, col = "cyan", 
        main = "Perbandingan harga rumah dengan jumlah kamar tidur")

ggplot(data = bin, aes(x = as.factor(`Kamar Tidur`), y = Harga))+
         geom_boxplot(colour = "darkblue") +
         ggtitle("Perbandingan harga rumah dengan jumlah kamar tidur")

boxplot(Harga ~ `Kamar Mandi`, data = bin, col = "cyan", 
        main = "Perbandingan harga rumah dengan jumlah kamar mandi")

ggplot(data = bin, aes(x = as.factor(`Kamar Mandi`), y = Harga))+
  geom_boxplot(colour = "darkblue") +
  ggtitle("Perbandingan harga rumah dengan jumlah kamar mandi")

boxplot(Harga ~ `Lingkungan`, data = bin, col = "cyan", 
        main = "Perbandingan harga rumah dengan tipe lingkungan")

ggplot(data = bin, aes(x = as.factor(`Lingkungan`), y = Harga))+
  geom_boxplot(colour = "darkblue") +
  ggtitle("Perbandingan harga rumah dengan tipe lingkungan")

with(bin, plot(Tahun, Harga, col = "cyan", main = "Perbandingan harga rumah dengan tahun dibuatnya"))
model <- lm(Harga~Tahun, data = bin)
abline(model, col = "yellow", lwd = 2)

library(ggplot2)
ggplot(data = bin, aes(x=Tahun, y=Harga)) +
  geom_point(size=2, color = "cyan") + labs(title = "Perbandingan harga rumah dengan tahun dibuatnya") +
  geom_smooth(method = "lm", se = FALSE, color = "yellow", linewidth = 1.2) +
  theme(axis.text = element_text(size = 8),
        axis.title = element_text(size = 12),
        plot.title = element_text(size = 15, face="bold"))
