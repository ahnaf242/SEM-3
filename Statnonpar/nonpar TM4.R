tabel1 = matrix(c(84, 132, 16, 18),ncol = 2)
colnames(tabel1)=c("Berkecambah","Tidak Berkecambah")
rownames(tabel1)=c("Perlakuan","Tanpa Perlakuan")
tabel1

uji1=chisq.test(tabel1)
uji1

#Setting Directory
setwd("D:/SEM 3/Statnonpar")

#Import Data
#library(readxl)
#Data = read.excel("Data.xlsx")
Data=read.table("Data.txt",header=TRUE)
View(Data)

library(mvtnorm)

Uji2=bartlett.test(Diameter~Batch,data=Data)
Uji2

library(misty)
uji3=test.levene(Diameter~Batch,data=Data,method = "mean",conf.level = 0.95)
uji3