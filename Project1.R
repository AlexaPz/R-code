#####################################
# PROGRAMMER: Alexa Perez
# PANTHER ID: 6320502
#
# CLASS: COP4830
# SECTION: Your class section: RVAA 1258
# SEMESTER: Fall 2025
# CLASSTIME: Online
# CERTIFICATION: I understand FIU’s academic policies, and I certify that this
# work is my own and that none of it is the work of any other person.
#=============================================================================


# Install xlsx package in R
install.packages("readxl")        

# Load xlsx package in R
library("readxl")
library("caret")



modelData  <- read_excel("CAP4830_HW2_Data.xlsx", 1)

names(modelData)                


##############################################
# Model 1
 
model1 <- lm(UNRATE_PCH ~ DFII10_PCH + CPILFESL_PCH + XTEITT01CNM156S_PCH +
               DCOILWTICO_PCH + PCOPPUSDM_PCH + PCE_PCH + WPU101_PCH +
               GPDIC1_PCH + RRVRUSQ156N_PCH, data = modelData)

summary(model1)                         

plot(density(model1$residuals), main="Model 1 Density Plot", ylab="Density")
polygon(density(model1$residuals), col="blue")

# Shapiro Test
shapiro.test(model1$residuals)


##############################################
# Model 2 - Refinement


model2 <- lm(UNRATE_PCH ~ DFII10_PCH + CPILFESL_PCH + DCOILWTICO_PCH + PCE_PCH,
             data = modelData)

summary(model2)

summary(model1)$adj.r.squared

summary(model2)$adj.r.squared

# Density Plot for 2
plot(density(model2$residuals), main="Model 2 Density Plot", ylab="Density")
polygon(density(model2$residuals), col="green")



# Model 3
model3 <- lm(UNRATE_PCH ~ DFII10_PCH + DCOILWTICO_PCH + GPDIC1_PCH,
             data = modelData)

summary(model3)

# Density plot for 3
plot(density(model3$residuals), main="Model 3 Density Plot", ylab="Density")
polygon(density(model3$residuals), col="purple")

# Model 4 split
set.seed(100)
trainingRowIndex <- sample(1:nrow(modelData), 0.6*nrow(modelData))
trainingData <- modelData[trainingRowIndex, ]
testData <- modelData[-trainingRowIndex, ]

model4 <- lm(UNRATE_PCH ~ DFII10_PCH + CPILFESL_PCH + DCOILWTICO_PCH, data = trainingData)

summary(model4)

# Prediction
distPred <- predict(model4, testData)
head(distPred)

actuals_preds <- data.frame(index = 1:nrow(testData),
                            actuals = testData$UNRATE_PCH,
                            predicteds = distPred)
cor(actuals_preds$actuals, actuals_preds$predicteds)

# Actual vs Predicted
plot(actuals_preds$index, actuals_preds$actuals, col="red", pch=16,
     xlab="Index", ylab="UNRATE_PCH", main="Actual vs Predicted Values")
points(actuals_preds$index, actuals_preds$predicteds, col="yellow", pch=16)
legend("topright", legend=c("Actual", "Predicted"), col=c("red","yellow"), pch=16)

rmse_model2 <- mean(model2$residuals^2)
rmse_model2

control <- trainControl(method="cv", number=10)
kfold_model <- train(UNRATE_PCH ~ DFII10_PCH + CPILFESL_PCH + DCOILWTICO_PCH,
                     data=modelData,
                     method="lm",
                     trControl=control)
print(kfold_model)
