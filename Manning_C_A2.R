#Connor Manning
#Feb 14
#Regression

url <- "https://raw.githubusercontent.com/JWarmenhoven/ISLR-python/master/Notebooks/Data/Boston.csv"

dat <- read.table(file = url, header = TRUE, sep = ',')

head(dat)

hist(x = dat$nox)
abline(v = 0.53, col="red")
abline(v = mean(dat$nox), col="green")

dat$chas.f <- factor(x = dat$chas, levels = c(0,1), labels = c("away from river","close to river"))

head(dat)

boxplot(x = dat$nox, horizontal = TRUE)

boxplot(dat$nox ~ dat$chas.f, horizontal = TRUE, notch = TRUE)
#includes all rows, doesnt include column 4 or 15
pairs(dat[,-c(4,15)])
round(cor(dat[,-c(4,15)]),2)
#number of rows with complete data
nrow(dat[complete.cases(dat),])
#set dat to dat with no null/missing values
dat <- dat[complete.cases(dat)]
#creating samples and index
set.seed(123)
n <- ceiling(nrow(dat)*.80)
index <- sample(x = 1:nrow(dat), size = n, replace = FALSE)
training <- dat[index, ]
testing <- dat[-index, ]
#creating linear model and analyzing
names(dat)
lm1 <- lm(medv ~ crim+zn+indus+chas+nox+rm+age+dis+rad+tax+ptratio+black+lstat+medv+chas.f, data = training)
summary(lm1)
4.725 / mean(dat$medv)
#RSE
yhat <- predict(object = lm1, newdata = testing)
sqrt(sum((testing$medv - yhat)^2) / (nrow(testing) - 13 - 1))
#R^2
sse <- sum((testing$medv - yhat)^2)
sum((testing$medv - mean(testing$medv))^2)
sst <- sum((testing$medv - mean(testing$medv))^2)
1-(sse / sst)
