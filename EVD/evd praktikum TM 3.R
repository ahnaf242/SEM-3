#install.packages("dplyr")

library(dplyr)
cars <- mtcars
dim(cars)
names(cars)[1:3]

#select() function
subset <- select(cars, mpg:disp)
subset

subset <- select(cars, -(mpg:disp))
subset

subset <- select(cars, ends_with("t"))
str(subset)

subset <- select(cars, starts_with("d"))
str(subset)

#filter() function
cars.f <- filter(cars, mpg > 20)
cars.f
str(cars.f)
summary(cars.f)
summary(cars.f$mpg)

cars.f <- filter(cars, mpg > 20 & wt > 2)
cars.f
str(cars.f)
summary(cars.f)


select(cars.f, mpg, wt)

#arrange() function
cars <- arrange(cars, mpg)
cars
cars <- arrange(cars, desc(mpg))#desc = descending
cars

#rename() function
cars <- rename(cars, weight = wt, hpwr = hp)
head(cars[, 1:11], 3)

#mutate() function
cars <- mutate(cars, weight = weight - mean(weight, na.rm = TRUE))
head(cars)

#group_by() function
cars.vs <- group_by(cars, vs)
cars.vs
summarize(cars.vs, mpg)

#=====================================================================================================================
#load data
cars <- mtcars

#scatterplot
with(cars, plot(mpg, wt))
abline(h = 2.5)
abline(h = 2.5, lwd = 1, lty = 2)

#histogram
hist(cars$mpg, col = "green", main = "miles per gallon")
abline(v = 20, lwd = 2)
abline(v = median(cars$mpg), col = "magenta", lwd = 4)

#boxplot
boxplot(cars$mpg, col = "blue")
abline(h = 17)
boxplot(mpg ~ vs, data = cars, col = "red")

#barplot
library(dplyr)
table(cars$vs) %>% barplot(col = "wheat")

#=====================================================================================================================
#install.packages("tidyverse")
library(tidyverse)

#install.packages("ggplot2")
library(ggplot2)

#install.packages("devtools")
library(devtools)

#=====================================================================================================================
library(ggplot2)
qplot(wt ,mpg, data = mtcars)

qplot(wt ,mpg, data = mtcars, colour = I("green"))
qplot(wt ,mpg, data = mtcars, colour = cyl)
qplot(wt ,mpg, data = mtcars, size = cyl)

qplot(wt ,mpg, data = mtcars, facets = . ~ am)

  