##############################
#Zoology800 Homework Week 11 #
##############################

# Author: Frank
# Data: Nov-13-2025


#*********************************************************
#Homework Week 10
#Submission instructions
#Submit a single URL to a public GitHub repository on Canvas.  Please make sure it works – i.e., that you can clone the repo as a project yourself.  Be sure to indicate in the submission who is in your group.  Submit a single URL for each group, but if you’re not the one submitting the URL, submit a comment mentioning the name of the person submitting for your group.

#*********************************************************

#*********************************************************
#Problem
#Ordinary least squares regression is a valuable tool, but one that comes with several important assumptions that should be checked.  Violations of these assumptions can sometimes result in diffed estimates of the regression parameters with consequences for the accuracy of predictions.

#Objective 1
#Find real data related to your research focus that fits the assumptions of ordinary least squares regression, estimate the regression parameters, and compare model2024gswearlyTref predictions at two X values.
#A. Using either your own data or data that you find in an online database find two continuous variables that might reasonably be hypothesized to have a causal association (i.e., one variable is clearly the response, Y, and the other the predictor, X) and have sufficient numbers of paired observations (> 30).
#B. Using lm(), fit a linear regression to these data.
#C. Evaluate the model2024gswearlyTref residuals for signs that regression assumptions are violated.  You should evaluate at least three assumptions and for each one state to what extent you believe it is violated and how you know.  You should plot figures and write your response as comments embedded in the code.
#D. Generate predictions and associated prediction intervals for two X values: one at the median of X and the other at the 95th percentile of X.  How do the prediction intervals differ?

#***********************************************************

library(ggplot2)
library(dplyr)

# read the data set
gsw2024 <- readRDS("data/north_2024_test_data_cleaned.rds")
gsw2024

#A
summary(gsw2024$gsw_early)
summary(gsw2024$Tref_early)
length(na.omit(gsw2024$gsw_early))  
length(na.omit(gsw2024$Tref_early))

#B
model2024gswearlyTref <- lm(Tref_early ~gsw_early, data = gsw2024)
summary(model2024gswearlyTref)  # check the model2024gswearlyTref


#C
par(mfrow = c(2,2))
plot(model2024gswearlyTref)  

# 1. Linear Relationship
plot(gsw2024$Tref_early, gsw2024$gsw_early, main="Scatterplot of Y vs X")
abline(model2024gswearlyTref, col="red")

#I think from the Residuals vs Fitted plot, the red loess curve is clearly curved, indicating violation of the linearity assumption.The spread of residuals is not constant across fitted values, which means could not be a fit line model. 


# 2. Normal Q-Q
qqnorm(residuals(model2024gswearlyTref))
qqline(residuals(model2024gswearlyTref), col = "red")

#The Q-Q plot is has very substantial deviation from the 1 to 1 line, especially in the upper tail, indicating that residuals are strongly non-normal. I think this violates the normality assumption.

# 3. Residual Normality
hist(residuals(model2024gswearlyTref), main="Histogram of Residuals")
shapiro.test(residuals(model2024gswearlyTref))  # 正态性检验
#It is clear that the Scale-Location plot has an upward trend in the red line, suggesting increasing residual variance with fitted values. I think is indicates heteroscedasticity and aginst of the constant variance assumption, 


# 4. Homogeneity of residual variance
plot(fitted(model2024gswearlyTref), residuals(model2024gswearlyTref), main="Residuals vs Fitted")
abline(h=0, col="red")


#***********************************************************
#Objective 2
#I’ve said in class that the regression parameter estimates are fairly robust to modest deviations from normality.  However, estimates of uncertainty or more sensitive.  Evaluate whether this is true.
#A.	Generate linear regression data where the error in the response variable Y is not quite normally distributed (but still unimodal).  A lognormal or negative binomial distribution should work.  No error in X this time. 100 X, Y pairs should be good.
#B.	Fit a linear regression to the data.
#C.	Repeat this process and keep track of the true and estimated slope and intercept. 
#D.	How well do the estimated slope and intercept match the true values?
#E.	For each simulation, generate a 95% prediction interval for each X value.
#F.	What fraction of your data (Y values) falls within the 95% prediction interval?  
#G.	What does this imply for how your estimated uncertainty in the predictions compares to the true uncertainty.

#***********************************************************

#A
n <- 100          # 每次模拟 100 个点
a_true <- 7       # 真实截距
b_true <- 5       # 真实斜率

# 用 lognormal 产生偏态误差
meanlog <- 0
sdlog <- 2

X <- runif(n, 0, 25)    # make the X without error
err <- rlnorm(n, meanlog, sdlog)
err <- err - mean(err)
Y <- a_true + b_true * X + err

#B
modelO2 <- lm(X ~ Y)
summary(modelO2)  

ggplot(data.frame(Y = Y), aes(x = Y)) +
  geom_histogram(bins = 30, color = "black", fill = "blue") +
  labs(
    title = "Histogram of Y",
    x = "Y",
    y = "Count"
  ) +
  theme_minimal()

ggplot(data.frame(X, Y), aes(x = X, y = Y)) +
  geom_point() +                                  
  geom_smooth(method = "lm", se = TRUE, color = "red") +  
  labs(
    title = "Linear Regression: X ~ Y",
    x = "x",
    y = "Y"
  ) +
  theme_minimal()

#C
simO2 <- 1000     #Simulate 1000 times

# Store Results 
est_a <- numeric(simO2)  #Save the intercept of the regression model to est_a[i].
est_b <- numeric(simO2)  #Save the slope of the regression model to est_b[i].
coverage <- numeric(simO2)

for (i in 1:simO2) {
  X <- runif(n, 0, 20) 
  err <- rlnorm(n, meanlog, sdlog)
  err <- err - mean(err)
  Y <- a_true + b_true * X + err
  modelO2_1 <- lm(Y ~ X)
  
  est_a[i] <- coef(modelO2_1)[1]   
  est_b[i] <- coef(modelO2_1)[2]
  
  #E the prediction interval for each X
  pred <- predict(modelO2_1, interval = "prediction")
  
  #f Calculate the proportion of the true Y that falls within the PI.
  coverage[i] <- mean(Y >= pred[, "lwr"] & Y <= pred[, "upr"]) 
}


# D the different between estimates and true values of slope & intercept 
mean(est_a); mean(est_b)
diff_a <- mean(est_a) - a_true
diff_b <- mean(est_b) - b_true
diff_a; diff_b
# this reslut show that the estimates slope and intercept are really have a little difference with the true values. 

#G
mean(coverage)       
sd(coverage)         
quantile(coverage, c(.05, .25, .5, .75, .95))

#It shows that most of Y is still within the estimated range.

ggplot(data.frame(coverage = coverage), aes(x = coverage)) +
  geom_histogram(bins = 15, fill = "blue", color = "black") +
  geom_vline(xintercept = 0.95, color = "red", linetype = "dashed", size = 1) +
  labs(
    title = "Distribution of Prediction Interval Coverage",
    x = "Coverage",
    y = "Count"
  ) +
  theme_minimal()

#########################################################################
#Using your code from last week’s homework, add a two-level categorical X value and simulate sufficient data (say 100 observations total, split evenly between the two levels) to estimate the parameters of an ANCOVA model.  You can decide whether there is an interaction or not (same slopes but different intercepts different slopes and intercepts) or even whether the categorical variable matters at all.
###################################################################

set.seed(123)

# Number of observations per group
n <- 50  

# Continuous predictor
x_A <- runif(n, 0, 10)
x_B <- runif(n, 0, 10)

# Define true model parameters
# Different intercepts and slopes for demonstration
intercept_A <- 5
slope_A <- 2
intercept_B <- 7
slope_B <- 3

# Simulate response variable Y
y_A <- intercept_A + slope_A * x_A + rnorm(n, mean = 0, sd = 2)
y_B <- intercept_B + slope_B * x_B + rnorm(n, mean = 0, sd = 2)

# Combine into one data frame
data <- data.frame(
  x = c(x_A, x_B),
  y = c(y_A, y_B),
  group = factor(rep(c("A", "B"), each = n))
)

# Fit ANCOVA model (with interaction)
model_int <- lm(y ~ x * group, data = data)
summary(model_int)

model_no_int <- lm(y ~ x + group, data = data)
summary(model_no_int)


ggplot(data, aes(x = x, y = y, color = group)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "ANCOVA Model with Interaction (Different Slopes)",
    x = "X",
    y = "Y",
    color = "Group"
  ) +
  theme_minimal()


ggplot(data, aes(x = x, y = y, color = group)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, formula = y ~ x, aes(group = 1)) +
  labs(
    title = "ANCOVA Model without Interaction (Parallel Slopes)",
    x = "X",
    y = "Y",
    color = "Group"
  ) +
  theme_minimal()


data$pred_no_int <- predict(model_no_int)

ggplot(data, aes(x = x, y = y, color = group)) +
  geom_point(alpha = 0.5) +
  geom_line(aes(y = pred_no_int), size = 1) +
  labs(
    title = "ANCOVA: Same Slope, Different Intercepts",
    x = "X",
    y = "Y"
  ) +
  theme_minimal()

#***********************************************************
#Write a brief (2-3 sentence) ecological scenario for these data and give the variables related names and units.  Finish with an ecological question that  fits the ANCOVA format.  For example: “Does the depth distribution of  pigmented and unpigmented Daphnia (a crustacean zooplankton) respond similarly to changes in light intensity?”  There’s a continuous response variable (depth), a continuous predictor (light intensity), and a two-level factor (pigmentation)
#***********************************************************

# when I use the model that set the could have different slope, This is the coefficient of the interaction term, which is the increment of the effect of x on Y in group B relative to group A. For example, I measured the photosynthetic rate of two plant types — one with big leaf with large leaf dry mass and one with small leaf dry mass. The goal is to understand how light availability influences carbon assimilation in plants with different leaf mass characteristics. Then the reslut show it is different.  If I use the no interaction model, which means light has the same effect on the photosynthetic rate of both plant types, but the overall rate is higher in the larger-leaved plants. If I use With interaction → Light has different effects on the photosynthetic rate of the two plant types; the larger-leaved plants increase their rate faster/slower. Form x:groupB  can see that p-value is significant, it indicates that the two categories differ clearly, so the model with separate slopes (the interaction model) should be used.


#****************************************************************************
#*simulation and estimation of linear models with one categorical and one continuous predictor
#*Exchange data (.csv file) with a partner.  Share only the data and the  ecological background and question.  Don’t share your simulation code or parameters.  That is, don’t give them the answer
#*Fit alternative models to the data given to you, starting with the full  model (both X variables and their interaction), and reducing down until only statistically significant terms remain
#*Write 2-3 sentences explaining the results in ecological terms and directly answering the question posed
#****************************************************************************
#*
#****************************************************************************
#This study is from Evan, and talk about "How does tree growth (y) in response to soil moisture (x) compare between pinyon and juniper trees?"
#****************************************************************************

tree_growth <- read.csv("data/pinyon_juniper_growth.csv")
head(tree_growth)

growth_model_int <- lm(growth_mm ~ vwc_percent*species, data = tree_growth)
summary(growth_model_int)


ggplot(tree_growth, aes(x = vwc_percent, y = growth_mm, color = species)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Tree growth in response to soil moisture",
    x = "vwc",
    y = "growth(mm)",
    color = "species"
  ) +
  theme_minimal()

growth_model_no_int <- lm(growth_mm ~ vwc_percent + species, data = tree_growth)
summary(growth_model_no_int )



ggplot(tree_growth, aes(x = vwc_percent, y = growth_mm, color = species))+
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, formula = y ~ x, aes(group = species)) +
  labs(
    title = "Tree growth in response to soil moisture",
    x = "vwc",
    y = "growth(mm)",
    color = "species"
  ) +
  theme_minimal()

# Using the model with different slopes, the reslut shows that soil moisture had a significant effect on the intercepts of Juniper and Pinyon, but their slopes did not differ substantially. Therefore, a simpler model with no-interctaion can be used. This suggests that the effect of soil moisture on the growth of the two tree species is similar in terms of how growth responds to increasing moisture. However, their baseline growth differs: Juniper shows higher growth than Pinyon under the same moisture level, but the rate of increase with additional moisture is comparable between the two species.