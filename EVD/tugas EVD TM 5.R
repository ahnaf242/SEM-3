data(CPS85, package = 'mosaicData')

data(iris)
par(mar = c(3,0,3,0), xpd = TRUE)
pairs(iris[,1:4], col=iris$Species, main="Pairs Plot of Iris Data")

legend('topleft', c('Setosa','virginica','versicolor'), pch = c(1, 1, 1),
       col=c('black','red', 'green'), title = 'Species',cex=0.5, horiz = TRUE) 

y_axis <- 1:10
plot(y_axis, main="Line Plot", xlab="index",
     ylab="Y", ylim=c(0,10))

data(Marriage, package="mosaicData")
count_officialTitle <- table(Marriage$officialTitle)
par(mar = c(5, 8, 4, 2)) #adjust margins
barplot(count_officialTitle, main="Marriages by
officiate",
        names.arg=levels("officialTitle"), horiz=TRUE, las=1,,
        xlim=c(0,50))

count_officialTitle