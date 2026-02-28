#========================================================================
# PROGRAMMER: Alexa Perez
# PANTHER ID: 6320502
#
# CLASS: COP4830
# SECTION: RVAA 1258
# SEMESTER: Fall 2025
# CLASSTIME: Online
# CERTIFICATION: I understand FIU’s academic policies, and I certify that this
# work is my own and that none of it is the work of any other person.
#=============================================================================

# install.packages('triangle')

library(triangle)

#######################################################

# inputs data frame 
inputs <- data.frame(
  q1 = rtriangle(2000, a = 0, b = 1500, c = 1200),
  q2 = rtriangle(2000, a = 0, b = 3500, c = 1000),
  p  = rtriangle(2000, a = 10, b = 17.5, c = 12.5),
  s  = rexp(2000, rate = 10) 
)

# plot histogram 
par(mfrow = c(4, 1))
par(mar = c(4, 4, 2, 1))
options(scipen = 999)

hist(inputs$q1, main = "Histogram: q1 (Triangular 0,1500,1200)", xlab = "q1")
hist(inputs$q2, main = "Histogram: q2 (Triangular 0,3500,1000)", xlab = "q2")
hist(inputs$p, main = "Histogram: p (Triangular 10,17.5,12.5)", xlab = "p")
hist(inputs$s, main = "Histogram: s (Exponential λ=10)", xlab = "s")

par(mfrow = c(1, 1))

# outputs data frame
outputs <- data.frame(q1 = double(), q2 = double(), p = double(), s = double(), value = double())

# run Monte Carlo 1000 times
for(i in 1:1000){
  q1 <- sample(inputs$q1, 1)
  q2 <- sample(inputs$q2, 1)
  p  <- sample(inputs$p, 1)
  s  <- sample(inputs$s, 1)
  
  # model: f(q1, q2, p, s) = (2700 – q1 – q2)*p – (s*p)
  value <- (2700 - q1 - q2) * p - (s * p)
  
  outputs <- rbind(outputs, data.frame(q1, q2, p, s, value))
}

# histogram 
hist(outputs$value, main = "Histogram of outputs$value", xlab = "outputs$value")

# empirical CDF with plot
empiricalCDF <- ecdf(outputs$value)
plot(empiricalCDF, main = "Empirical CDF", xlab = "outputs$value", ylab = "F(x)")

# calculate values for R-console
percentiles <- quantile(outputs$value, probs = seq(0, 1, by = 0.1))
percentiles

#  P20 to P80 from empirical
sprintf("P20 to P80: [ %.2f , %.2f ]", percentiles["20%"], percentiles["80%"])

# storage matrix 
storage <- matrix(ncol = 100, nrow = 250)

for(i in 1:100){
  simulationData <- data.frame(q1 = double(), q2 = double(), p = double(), s = double(), value = double())
  
  for(j in 1:250){
    q1 <- sample(inputs$q1, 1)
    q2 <- sample(inputs$q2, 1)
    p  <- sample(inputs$p, 1)
    s  <- sample(inputs$s, 1)
    value <- (2700 - q1 - q2) * p - (s * p)
    simulationData <- rbind(simulationData, data.frame(q1, q2, p, s, value))
  }
  
  storage[, i] <- simulationData$value
}

# convert matrix 
storage <- data.frame(storage)

# cltData data frame
cltData <- data.frame(mean = colMeans(storage))

# cltData histogram
hist(cltData$mean, main = "Histogram of cltData", xlab = "Mean Values")

# Shapiro test for distribution
shapiro.test(cltData$mean)

# Question 14
# The data in cltData is normally distributed because of a p-value >0.05.

# 80% confidence interval and output
n <- nrow(cltData)
cltMean <- mean(cltData$mean)
cltSD <- sd(cltData$mean)
margin <- qt(0.90, df = n - 1) * cltSD / sqrt(n)

lowerBound <- cltMean - margin
higherBound <- cltMean + margin
sprintf("80%% Confidence Interval: [ %.2f , %.2f ]", lowerBound, higherBound)

