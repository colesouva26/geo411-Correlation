#Geography 411 - Homework 3
#Name: Cole Souva
#Description: Analysis of Life expectancy vs GDP correlation

# Part 3 - Reading data file

wdt <- read.csv("WorldDataTable.csv")
wdt[1:10,]
head(wdt,10)

# Part 4 - Histograms
hist(wdt$LifeExpectancy)
hist(wdt$GDPPerCapita)

# Part 5 - Scatter plot
plot(wdt$GDPPerCapita, wdt$LifeExpectancy,
     xlab="GDP Per Capita",
     ylab="Life Expectancy",
     main= "GDP Per Capita vs Life Expectancy")

# Part 6 - Pearson's Correlation test

#<1> H0: rho = 0
#<2> Ha: rho /= 0 or rho > 0 or rho < 0
#<3> alpha = 0.05
#<4>
r <- cor(wdt$GDPPerCapita,wdt$LifeExpectancy,method="pearson")
r

n <- length(wdt$GDPPerCapita)
t <- (r * sqrt(n-2)) / sqrt(1-r^2)
tcrit <- qt(p = 0.025, df = n-2, lower.tail= TRUE)
cor.test(wdt$GDPPerCapita,wdt$LifeExpectancy,method = "pearson")
#<5> Graph
#<6> correlation is not equal to 0 therefor we reject H0

# Part 7 - Spearman's COrrelation test

#<1> H0: rho_s = 0
#<2> HA: rho_s < 0
#<3> alpha = 0.05
#<4>
rs <- cor(wdt$GDPPerCapita,wdt$LifeExpectancy,method = "spearman")
rs

ts <- rs * sqrt(n-1)

tcrits <- qt(p = 0.025, df = n-1, lower.tail= TRUE)

cor.test(wdt$GDPPerCapita,wdt$LifeExpectancy, method = "spearman")
#<5> Graph
#<6> rho is not equal to zero therefor we reject H0

# Part 8 - Labeled Scatter Plot
plot(wdt$GDPPerCapita, wdt$LifeExpectancy, col = "white")
sampleWDT <- wdt[sample(1:172,50),]
text(wdt$GDPPerCapita,wdt$LifeExpectancy, labels = wdt$Country, cex = 0.5)

# Discussion Questions

# a. Both of the tests result in the same conclusion which is that we reject H0. I believe this is the case because of the shape of the data
# b. I believe that the correlation coefficients would change as it would alter the x averages.
# c. I would use Spearman's correlation test as the 