
url <- "https://raw.githubusercontent.com/fammediavilla2/datasets/main/euro_food.csv"
dat <- read.table(file = url, header = TRUE, sep = "," )

dat[, 3:18] <- scale(dat[, 3:18], center = TRUE, scale = TRUE)
head(dat)

# Kmeans
#
# initialize an empty vector of type character
tot.withinss <- vector(mode="character", length=10)

set.seed(123)

# Collect the total within sum of squares in each case
for (i in 1:10){
  irisCluster <- kmeans(dat[,3:18], center=i, nstart=1)
  tot.withinss[i] <- irisCluster$tot.withinss
} 
plot(1:length(tot.withinss), tot.withinss, type="b", pch=19,
     main="Elbow Plot",
     ylab="Total Within SS",
     xlab="Number of centers (clusters)")

set.seed(123)
res <- kmeans(dat[,3:18], center=4, nstart=25)
res
#row 2 products all negative
#row 4 products all positive

dat$kCluster <- res$cluster
head(dat)

dat[dat$kCluster==1, 2]
dat[dat$kCluster==2, 2]
dat[dat$kCluster==4, 2]
res$centers

library(cluster)
clusplot(x = dat, dat$kCluster, color=T, shade=T, labels=0, lines=0) 
