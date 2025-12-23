#Connor Manning, Mon/Wed, 3:30-4:50

#Question 1
wt <- 150
ht <- 68
bmi <- (wt * 703)/(ht^2)
bmi

#question 2
x <- 14 * .51
sqrt(x)
x^(1/3)
n <- c(1:5)
x^(1/n)

#question 3
weight <- c(69,62,57,59,59,64,56,66,67,66)
weight.s <- sort(weight)
weight <- weight * 2.20462
summary(weight)
mean(weight)
var(weight)
sd(weight)
range(weight)
#count(weight) > mean(weight)
#5 weigh above average

#question 4
height <- c(62,58,61,61,59,64,63,61,60,62)
bmi <- (weight *703) / (height^2)
bmi

#question 5 
?seq
seq1 <- seq(from = 0, to = 1, by = .1)
?rep
seq2 <- rep(1:3, times = 3)
seq2
seq3 <- rep(c("a","c","e","g"), each = 3)
seq3
seq4 <- rep(c("a","c","e","g"), times = 3)
seq4
