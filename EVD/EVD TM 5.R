data(CPS85, package = 'mosaicData')

#membuat sacterplot menggunakan fungsi plot
plot(x = CPS85$exper, y = CPS85$wage, xlab="Experience", ylab = "Wage",
     main = "Scatterplot Experience vs Wage", col = "blue", ylim = c(0,50))

s1 = which(CPS85$sex == "M")
s2 = which(CPS85$sex == "F")
plot(CPS85$exper[s1], CPS85$wage[s1],
     xlim = range(CPS85$exper),
     ylim = range(CPS85$wage),
     xlab = 'Experience', ylab ='Wage', col = "blue")

points(CPS85$exper[s2], CPS85$wage[s2], pch=2, col="red")

#menambahan legenda
legend('topright', c('Male','Female'), pch=c(1,2),
       col=c('blue','red'), title = 'Sex')

#menambahkan garis
lines(range(CPS85$exper),c(9,9),lty=1)

data(iris)
pairs(iris[,1:4], col=iris$Species, main="Pairs Plot of Iris Data")

library(dplyr)
data(gapminder, package = "gapminder")
gapmind = filter(gapminder, gapminder$country == "United States")
plot(x=gapmind$year, y=gapmind$lifeExp, xlab = "Year", ylab = "Life Expectancy
(years)", main = "Life Expectancy in United States", col = "magenta", type ="o")


data(Marriage, package="mosaicData")

count_race <- table(Marriage$race)

barplot(count_race, main = "Participants by race",
        names.arg = c("American
Indian","Black","Hispanic","White"), ylab="Frequency")

data(Marriage, package="mosaicData")
count_officialTitle <- table(Marriage$officialTitle)
par(mar = c(5, 8, 4, 2)) #adjust margins
barplot(count_officialTitle, main="Marriages by
officiate",
        names.arg=c("Reverend","Pastor","Minister","Marriage
Official","Elder","Circuit Judge","Chief
Clerk","Catholic Priest","Bishop"), horiz=TRUE, las=1,
        xlim=c(0,50))

library(ggplot2)
data(mpg)
g <- sample(mpg$class)
x <- sample(mpg$drv)
tabl <- table(x, g)
barplot(tabl,las=2,ylab="Count",col=c("Blue", "Green",
"Orange"), legend.text = rownames(tabl), args.legend =
list(x = "topleft"))

colors = c("green","orange","brown")
months <- c("Mar","Apr","May","Jun","Jul")
regions <- c("East","West","North")

Values <- matrix(c(2,9,3,11,9,4,8,7,3,12,5,2,8,10,11),
nrow = 3, ncol = 5, byrow = TRUE)
barplot(Values, main = "total revenue", names.arg =
months, xlab = "month", ylab = "revenue", col = colors)

legend("topleft", regions, cex = .7, fill = colors)

colors = c("green","orange","brown")
months <- c("Mar","Apr","May","Jun","Jul")
regions <- c("East","West","North")
Values <- matrix(c(2,9,3,11,9,4,8,7,3,12,5,2,8,10,11),
                 nrow = 3, ncol = 5, byrow = TRUE)
barplot(Values, main = "total revenue", names.arg =
          months, xlab = "month", ylab = "revenue", col = colors,
        beside = TRUE)
legend("topleft", regions, cex = .7, fill = colors)

colors = c("green","orange","brown")
months <- c("Mar","Apr","May","Jun","Jul")
regions <- c("East","West","North")
Values <- matrix(c(0.2,0.3,0.2,0.4,0.2,
                   0.3,0.5,0.5,0.3,0.2,
                   0.5,0.2,0.3,0.3,0.6),
                 nrow = 3, ncol = 5, byrow = TRUE)
barplot(Values, main = "total revenue", names.arg =
          months, xlab = "month", ylab = "revenue", col = colors)
legend("topleft", regions, cex = .7, fill = colors)

labels <- c("American Indian","Black","Hispanic","White")
count_race <- table(Marriage$race)
percentages <- round(count_race / sum(count_race) * 100, 2) # Hitung persentase
labwithpercent <- paste(percentages, "%", sep=" ") # Gabungkan label dengan persentase
pie(count_race,labels = labwithpercent, col=c("green","darkgrey","orange","lightblue"))
legend("topleft",c("American Indian","Black","Hispanic","White"), fill =
         c("green","darkgrey","orange","lightblue"))

h <- hist(Marriage$age, ylab = "Frequency",
          xlab = "Age", col = "navy", ylim=c(0,35))
text(h$mids,h$counts,labels=h$counts,
     adj=c(0.5, -0.5))

h <- hist(Marriage$age, ylab = "Frequency",
          xlab = "Age", col = "navy", ylim=c(0,60),
          breaks = 4)
text(h$mids,h$counts,labels=h$counts,
     adj=c(0.5, -0.5))

data(Salaries, package="carData")
boxplot(Salaries$salary~Salaries$rank,
        xlab="Rank", ylab="Salary", main="Salary
distribution by rank", col =
          rainbow(ncol(Salaries)))

library("sm")
data(Salaries, package="carData")
group<-factor(Salaries$rank)
sm.density.compare(Salaries$salary, group, xlab
                   = "Salary", col=rainbow(length(levels(group))))
legend("topright", levels(group), col =
         rainbow(length(levels(group))), lwd = 2)

par(mfrow=c(1,2)) #set 1 baris dan 1 kolom
s1 = which(CPS85$sex == 'M')
s2 = which(CPS85$sex == 'F')
plot(CPS85$exper[s1],CPS85$wage[s1],main='Male',xlab='Experience',ylab='Wage', col="blue")
plot(CPS85$exper[s2],CPS85$wage[s2],main='Female',xlab='Experience',ylab='Wage', col="red")