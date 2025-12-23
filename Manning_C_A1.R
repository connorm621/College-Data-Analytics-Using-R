## Connor Manning
## QMST 3339
## In Class Activity 1

# Storing data in data var
SmokeBan <- read.table(file = "https://raw.githubusercontent.com/fammediavilla2/datasets/main/SmokeBan.csv", header = TRUE, sep = ",")
#First 6
head(SmokeBan)
#Last 6
tail(SmokeBan)
#Summarize variable age
summary(SmokeBan$age)
#Records 7600-7605
subset_df <- SmokeBan[7600:7605, ]
subset_df
#Retreieve records of females older than 80
subset_df <- SmokeBan[SmokeBan$age > 80 & SmokeBan$gender == "female", ]
subset_df
#How many records of females older than 60
subset_df <- SmokeBan[SmokeBan$age > 60 & SmokeBan$gender == "female", ]
nrow(subset_df)
#Median Age by smoker groups "yes,no"
aggregate(x = SmokeBan$age, by = list(SmokeBan$smoker), FUN = median)
#INQR for smoker groups
aggregate(x = SmokeBan$age, by = list(SmokeBan$smoker), FUN = IQR)
#median age by education
aggregate(x = SmokeBan$age, by = list(SmokeBan$education), FUN = median)
#INQR for education
aggregate(x = SmokeBan$age, by = list(SmokeBan$education), FUN = IQR)
