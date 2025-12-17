isi <- c(600.01,600.05,600.09,600.08,600.06,600.02,600.03,600.04,600.05,600.07,600.01,600.03,600.05,600.09,600.08,600.00,600.01,600.02,600.00,600.02,598.98,597.99,600.01,587.00,591.97)

batch1 <- c(rep('A',5),rep('B',5),rep('C',5),rep('D',5),rep('E',5))

table <- data.frame(volume=isi, batch=batch1)

library(mvtnorm)

barlett <- bartlett.test(volume~batch, data=table)
barlett

#tolak H0