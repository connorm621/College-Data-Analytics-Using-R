# Connor Manning
# Assignment 5
# April 24, 24


url <-"https://raw.githubusercontent.com/fammediavilla2/datasets/main/email.csv"

dat <- read.table(file = url, header = T, sep = ",")

head(dat)

dat$time <- NULL

names(dat)

dat$spam <- factor(x = dat$spam, levels = c(0,1), labels = c("no spam", "spam"))

dat$to_multiple <- factor(x = dat$to_multiple, levels = c(0,1), labels = c("single", "multiple"))

dat$from <- factor(x = dat$from, levels = c(0,1), labels = c("no from", "from"))

dat$sent_email <- factor(x = dat$sent_email, levels = c(0,1), labels = c("not sent", "sent"))

dat$winner <- factor(x = dat$winner)

dat$format <- factor(x = dat$format, levels = c(0,1), labels = c("other", "HTML"))

dat$re_subj <- factor(x = dat$re_subj, levels = c(0,1), labels = c("no re:", "re:"))

dat$exclaim_subj <- factor(x = dat$exclaim_subj, levels = c(0,1), labels = c("no exc", "exc"))

dat$urgent_subj <- factor(x = dat$urgent_subj, levels = c(0,1), labels = c("not urgent", "urgent"))

dat$number <- factor(x = dat$number)

library(caret)

set.seed(123)

table(dat$spam)

# Log Reg model training

m_log <- glm(formula = spam ~ ., family = binomial(link = "logit"), data = training)

summary(m_log)

testing$prob_log <- predict(object = m_log, newdata = testing, type = "response")
# case 3 , 1.018064e-01 = .1018

head(testing)

testing$pred_log <- ifelse(test = testing$prob_log > 0.50, yes = "spam", no = "not spam")

head(testing)

tail(testing)

testing$pred_log <- factor(x = testing$pred_log)

ConfusionMatrix(data = testing$pred_log, reference = testing$spam, positive = "spam")

table(dat$spam)

nrow(training[training$spam == "no spam",])

nospamsubset <- dat[dat$spam == "no spam",]

nrow(nospamsubset)

set.seed(123)
index <- sample(1:3554, size = 367, replace = FALSE)

nospamsample <- nospamsubset[index, ]

balanceddata <- data.frame(rbind(nospamsample, dat[dat$spam == "spam", ]))

nrow(balanceddata)

index <- createDataPartition(y = balanceddata$spam, p = 0.80, list = FALSE)

training <- balanceddata[index, ]
testing <- balanceddata[-index, ]

m_log <- glm(formula = spam ~ ., family = binomial(link = "logit"), data = training)

summary(m_log)

testing$prob_log <- predict(object = m_log, newdata = testing, type = "response")
# case 3 , 1.018064e-01 = .1018

head(testing)

testing$pred_log <- ifelse(test = testing$prob_log > 0.50, yes = "spam", no = "not spam")

head(testing)

tail(testing)

testing$pred_log <- factor(x = testing$pred_log)

# Confusion Matrix

confusionMatrix(data = testing$pred_log, reference = testing$spam, positive = "spam")

library(nnet)

m_ann <- nnet(formula = spam ~ ., data = training, size = 5)

testing$prob_ann <- predict(object = m_ann, newdata = testing)
head(testing)

testing$pred_ann <- ifelse(test = testing$prob_ann > 0.50, yes = "spam", no = "not spam")

head(testing)

tail(testing)

testing$pred_ann <- factor(x = testing$pred_ann)

# Confusion Matrix

confusionMatrix(data = testing$pred_ann, reference = testing$spam, positive = "spam")
