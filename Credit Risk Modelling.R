#Working on  Financial and Credit risk models
library(ISLR) # Statistical learning
#Select the dataset from package to be used
data(Default) #Credit Card Deafault dataset
head(Default) # first rows of dataset
summary(Default) # Descriptive statistics
#Total amount that is at risk before default
total_risk <- sum(Default$balance)
print(total_risk)
#Fit Logistic regression to predict default 
model_pd <- glm(default ~ balance + income + student, data = Default, family = "binomial")
summary(model_pd) # results of GLM
# Calculate probability of Default
Default$predicted_pd <- predict(model_pd, type = "response")
#Predict the probability of Default
head(Default[, c("default", "balance", "income", "student", "predicted_pd")])
#Visualize predicted probability
hist(Default$predicted_pd, breaks = 50,
     main = "Predicted Probability of Default",
     xlab = "Probability of Default")
#Probability of Default Summary by Default status
aggregate(predicted_pd ~ default, data = Default, mean)
#Exposure at default/ Using Balance as exposure
Default$EAD <- Default$balance
print(head(Default$EAD)) # Generate the values
#Loss Given at Default
Default$LGD <- 1 # Assume Entire balance is lost on Default
print(head(Default$LGD))
#Expected Loss 
Default$EL <- Default$predicted_pd * Default$LGD * Default$EAD
head(Default$EL)
sum(Default$EL) #Total Portfolio
#Plot of Expected Loss Distribution
hist(Default$EL,col = 'red' ,main = "Expected Loss Distribution", xlab = "EL")
#Hypothesis testing with Chisquare distribution
table(Default$student, Default$default) # Generate a table
chisq.test(Default$student, Default$default)
#Generate boxplot for the Balance variable in Default
plot(Default$student,col='purple',
     main = "Distribution of Students Default",
     xlab = "Probability of Default",
     ylab = "Balance Density")
# Addresssing the Imbalance datasets problem
library(ROSE) # Balance dataset
Default_balanced <- ROSE(default ~ .,data = Default, seed = 123)$data
#summary of the balance datasets
summary(Default_balanced)
table(Default_balanced$default)
#Working on Linear Discriminant Analysis
library(MASS) # Applied statistics
#Convert the target variable to a factor
Default$default <- as.factor(Default$default)
#Run the Linear Discriminant Analysis
lda_model <- lda(default ~ student + balance + income, data = Default)
lda_model # Viewing the LDA results

