## Loading the Dataset into R
GLM.Bin = read.csv(choose.files())

## Extracting data sample
head(GLM.Bin)

##Getting summary Descriptive Data
summary(GLM.Bin)

#### Model fitting 
model.HF <- glm(target ~ age+cholestoral + sex + chest_pain_type + resting_blood_pressure + Max_heart_rate, data=GLM.Bin, family=binomial)
summary(model.HF)

##tabulating categorical variables 
Sex.tab=table(GLM.Bin$sex) ##Tabulating sex
Chestp.tab = table(GLM.Bin$chest_pain_type)##Tabulating Chest.pain type
Target.tab =table(GLM.Bin$target)##Tabulating response variable

##Data Visualization 
par(mfrow=c(2, 3)) ## Creating a 3 by 3 plots

##Checking the distribution of the quantitative variables 
boxplot(GLM.Bin$age~GLM.Bin$target,col = c("lightgreen", "red"), 
        main = "Fig. A:Age Distribution",
        xlab = "Status", 
        ylab = "Distribution")

boxplot(GLM.Bin$cholestoral~GLM.Bin$target,col = c("lightgreen", "red"), 
        main = "Fig. B:Dist of cholestorol lvl",
        xlab = "Status", 
        ylab = "Distribution")

boxplot(GLM.Bin$resting_blood_pressure~GLM.Bin$target, col= c("lightgreen", "red"), 
        main = "Fig. C:Distribution of BP",
        xlab = "Status", 
        ylab = "Distribution")

boxplot(GLM.Bin$Max_heart_rate~GLM.Bin$target,col= c("lightgreen", "red"), 
        main = "Fig. D:Max Heart Rate Distribution",
        xlab = "Status", 
        ylab = "Distribution")


## Creating barchat for the Distribution of Gender
barplot(Sex.tab, 
        col = c("pink", "lightblue"), 
        main = "Fig. E:Gender Distribution",
        xlab = "Sex", 
        ylab = "Count") 

##Creating barchat for the Distribution of Chest pain type
barplot(Chestp.tab, 
        col = c("green", "lightgreen", "orange", "red"), 
        main = "Fig. F:Distribution of Chest Pain Types",
        xlab = "Chest Pain Types", 
        ylab = "Count")


# Installing the necessary packages 
install.packages("ggplot2")
install.packages("reshape2")

# Load the libraries
library(ggplot2)
library(reshape2)


# Creating dummy variables for the factor columns
sex <- as.factor(GLM.Bin$sex)
chest_pain_type <- as.factor(GLM.Bin$chest_pain_type)

# Compute the correlation matrix
correlation_matrix <- cor(GLM.Bin[, sapply(GLM.Bin, is.numeric)])

# Melt the correlation matrix to convert it into a long format for ggplot2
melted_correlation_matrix <- melt(correlation_matrix)

# Generate the heat-map
ggplot(data = melted_correlation_matrix, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +  # This adds the fill color to the tiles
  geom_text(aes(label = round(value, 2)), size = 4, vjust = 1) +  # This adds the text labels
  scale_fill_gradient2(low = "lightgreen", high = "orange", mid = "lightblue",
                       midpoint = 0, limit = c(-1,1), space = "Lab") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, size = 12, hjust = 1),
        axis.text.y = element_text(size = 12)) +
  labs(x = '', y = '', title = 'Fig G:Correlation Heatmap') +
  coord_fixed()


# Load the necessary package
library(car)
library(statmod)

# diagnostic plots 
rQ <- qresid(model.HF) # quantile residual
mu <- fitted(model.HF) # fitted values
lp <- predict(model.HF, type = "link") # linear predictor
z <- resid(model.HF, type = "working") + lp # working response
rP <- resid(model.HF, type = "partial") # partial residuals
# plot of quantile residuals against transformed mu
par(mfrow = c(2, 2))
scatter.smooth(rQ ~ asin(sqrt(mu)), las = 1, ylab = "Quantile Residuals", 
               xlab = "Fitted Values (Transformed)", 
               main = "A: Quantile Residuals\n vs Fitted Values")
# plot of working response against linear predictor
scatter.smooth(z ~ lp, las = 1, ylab = "Working Responses", 
               xlab = "Linear Predictors", 
               main = "B: Working Responses\n vs Linear Predictors")

# Q-Q plot of quantile residuals
qqnorm(rQ, las = 1, main = "C: Q-Q plot")
qqline(rQ)

# plot of Cook's Distance
cooks_distance <- cooks.distance(model.HF)
# Plot Cook's distance
plot(cooks_distance, pch = 20, main = "D: Cook's Distance Plot", xlab = "Index", ylab = "Cook's Distance")

## Analysis of Deviance
Anova(model.HF, type = "III")
