library(ggplot2)
library(plyr)
library(dplyr)
library(ggpmisc)
library(GGally)
# This library is for calculating ROC-curves, AUC and
# confidence interval for AUc:
library(pROC)
# Hosmer-Lemeshow goodness of fit test:
library(ResourceSelection)

Data <- read.delim("plasma.txt")


# Part 0 ####


# 0 a ####

# Cut of value betaplasma ng/ml
a = 225.498 

# Beta caroten mass g/mol
beta_mass = 536.9 

# 0 b ####

Data$lowplasma <- as.numeric(Data$betaplasma < a)

Data$plasmacat <- factor(Data$lowplasma,
                                levels = c(0, 1),
                                labels = c("high", "low")
)


# Number in each category (high / low)
n <- table(Data$plasmacat)

# Procentage in low category
pl = 100 * n[2]/sum(n)




c(n, prob = pl)


# Part 1 ####

# 1 a #### 


# Factoring smokstat
Data$smokstat <- factor(Data$smokstat ,
                               levels = c(1, 2, 3), 
                               c("Never", "Former", "Current smoker")
)



# Creating table plasmacat vs smokstat
t1a <- table(Data$smokstat, Data$plasmacat)

# Adding odds for low betaplasma to the table
t1a <- cbind(t1a,
             low_odds = c(t1a[1, 2]/t1a[1, 1], 
                          t1a[2, 2]/t1a[2, 1],
                          t1a[3, 2]/t1a[3, 1])
)

# Adding probabilities for low betaplasma to the table
t1a <- cbind(t1a,
             low_prob = c(t1a[1, 2]/sum(t1a[1,1:2 ]),
                          t1a[2, 2]/sum(t1a[2, 1:2]),
                          t1a[3, 2]/sum(t1a[3, 1:2]))
)


# Create log model lowplasma vs smokstat

Log1a <- glm(plasmacat ~ smokstat,
                        family = "binomial",
                        data = Data)

# beta estimates and their confidence intervals
beta1a = cbind("beta" = Log1a$coefficients,
               confint(Log1a),
               "exp(beta)" = exp(Log1a$coefficients),
               exp(confint(Log1a))
)




# Making prediction with the model
Log1a.pred <- cbind(
  Data,
  p_hat = predict(Log1a, type = "response"),
  logit = predict(Log1a, se.fit = TRUE))
  


Log1a
# Use the model to estimate the probability of having
# a low plasma beta-carotene concentration for each of 
# the smoking categories, 

# Calculate confidence intervals for the log odds
lambda <- qnorm(1 - 0.05/2)
Log1a.pred$logit.lwr <- Log1a.pred$logit.fit - lambda * Log1a.pred$logit.fit
Log1a.pred$logit.upr <- Log1a.pred$logit.fit + lambda * Log1a.pred$logit.fit

# transform the log-odds intervals into C.I. for odds
Log1a.pred$odds.lwr <- exp(Log1a.pred$logit.lwr)
Log1a.pred$odds.upr <- exp(Log1a.pred$logit.upr)

# transform the odds intervals into C.I. for p
Log1a.pred$p.lwr <- Log1a.pred$odds.lwr / (1 + Log1a.pred$odds.lwr)
Log1a.pred$p.upr <- Log1a.pred$odds.upr / (1 + Log1a.pred$odds.upr)






# together with 95 % confidence intervals.






#____________________________GAMMAL_____________________________________

# Wald test
(Log1a.sum <- summary(Log1a))
lambda <- qnorm(1 - 0.05/2)

#Print odds and probs
t1a 

# Print betas and C.I
beta1a


# jÄMFÖR MED NILS-RAPPORTEN
# Prob/odds formulas for each smokstat from betas
# odds Never = exp(beta0)
# prob Never = odds Never / (1 + odds Never)
# odds Former = exp(beta0 + beta1)
# prob Never = odds Former / (1 + odds Former)
# odds Never = exp(beta0 + beta2)
# prob Never = odds Current / (1 + odds Current)

# USE MODEL TO PREDICT LOW BETA CAROTENE FOR EACH OF THE CATEGORIES

# H0: the feature is insignificant
# Throw away H0 if z > lambda
Log1a.sum
lambda


plasma.pred <- cbind(
  Prediction = c(Log1a.pred$p_hat[2], Log1a.pred$p_hat[1],Log1a.pred$p_hat[33]),
  "2.5%" = c(Log1a.pred$p.lwr[2], Log1a.pred$p.lwr[1], Log1a.pred$p.lwr[33]),
  "97.5%" = c(Log1a.pred$p.upr[2], Log1a.pred$p.upr[1], Log1a.pred$p.upr[33])
)

rownames(plasma.pred) <- c("Never", "Former", "Current")

#_______________________________________________________________________









#_____________________________ NY ______________________________________

# # Null model####
# (model.0 <- glm(highpm10 ~ 1, family = "binomial", data = pm10))
# # Model 1: cars####
# (model.1 <- glm(highpm10 ~ I(cars/1000), family = "binomial", data = pm10))
# # Model.oslo: cars*windspeed + tempdiff####
# (model.oslo <- glm(highpm10 ~ I(cars/1000)*windspeed + tempdiff,
#                    family = "binomial", data = pm10))




# Create log model lowplasma vs smokstat (again, because fuck , i do what i wanna)
model.smokstat <- glm(plasmacat ~ smokstat,
             family = "binomial",
             data = Data)

# beta estimates and their confidence intervals
(beta.smokstat = cbind("beta" = model.smokstat$coefficients,
               confint(model.smokstat),
               "exp(beta)" = exp(model.smokstat$coefficients),
               exp(confint(model.smokstat))
))

(sum.smokstat = summary(model.smokstat))



model.0 <- glm(plasmacat ~ 1,
                       family = "binomial",
                       data = Data)

(beta.0 = cbind("beta" = model.0$coefficients,
                       confint(model.0),
                       "exp(beta)" = exp(model.0$coefficients),
                       exp(confint(model.0))
))

(sum.0 = summary(model.0))

# Average Y:
mean(Data$plasmacat)
# or prediction in the null model;
predict(model.0, data.frame(x = NA), type = "response")

# compare with Null model using summaries
(D_diff <- sum.smokstat$null.deviance - sum.smokstat$deviance)
(df_diff <- sum.smokstat$df.null - sum.smokstat$df.residual)


# compare with Null model using the anova function:
(anova.0.smokstat <- anova(model.0, model.smokstat))
(D_diff =  anova.0.smokstat$Deviance[2])
(df_diff = anova.0.smokstat$Df[2])


#chi2-quantile to compare D_diff with:
qchisq(1 - 0.05, df_diff)
# or P-value:
pchisq(D_diff, df_diff, lower.tail = FALSE)




# 1 b #### 

# Fit log reg model low plasma(age)
Age = glm(lowplasma ~ age,
                family = "binomial",
                data = Data)



# Make a table with the betas, exp(beta)s and their C.I
Age.betas = cbind("beta" = Age$coefficients,
                        confint(Age),
                        "exp(beta)" = exp(Age$coefficients),
                        exp(confint(Age))
)

# Test of model params
Age.sum <- summary(Age)

# Calculate change from age for 1 and 10 years
Age.change = cbind( "1 year" = exp(Age$coefficients[2]),
                          "2.5 %" =  exp(confint(Age))[2, 1],
                          "97.5%" =  exp(confint(Age))[2, 2],
                          "10 years" = exp(Age$coefficients)[2]^10,
                          "2.5 %" =  exp(confint(Age))[2, 1]^10,
                          "97.5%" =  exp(confint(Age))[2, 2]^10
)
# Make predictions of the model then calculating confidence intervals
Age.pred <- cbind(
  Data,
  p_hat = predict(Age, type = "response"),
  logit = predict(Age, se.fit = TRUE))
Age.pred$logit.residual.scale <- NULL

# Calculate confidence intervals for the log odds
Age.pred$logit.lwr <- Age.pred$logit.fit - lambda * Age.pred$logit.se.fit
Age.pred$logit.upr <- Age.pred$logit.fit + lambda * Age.pred$logit.se.fit

# transform the log-odds intervals into C.I. for odds
Age.pred$odds.lwr <- exp(Age.pred$logit.lwr)
Age.pred$odds.upr <- exp(Age.pred$logit.upr)

# transform the odds intervals into C.I. for p
Age.pred$p.lwr <- Age.pred$odds.lwr / (1 + Age.pred$odds.lwr)
Age.pred$p.upr <- Age.pred$odds.upr / (1 + Age.pred$odds.upr)

# difference between the probability of having low plasma beta- carotene
diffData1b = data.frame(age = c(30, 31, 70, 71))
(plasma.ageDiff <- predict(Age, diffData1b, type = "response"))


# Relate it to the slope of the prob function... NOT SURE ABOUT THE SLOPE



# Plot lowplasma vs age with moving average
ggplot(Data, aes(x= age, y = lowplasma)) +
  geom_point()+
  geom_smooth() +
  labs(title = "Lowplasma vs age") +
  xlab("Age") + ylab("Low beta carotene prob") +
  theme(text = element_text(size = 18))



#Print betas with C.I
Age.betas



# Test model
#Using a Wald test as in 1.(a) we reject the null hypothesis that beta_1 (age) = 0 since 
#the p-value is 0.00154, which can also be seen from the confidence interval of beta_1 (age) since 0 is not inside the CI


Age.sum
lambda

# Change of 1 year =  exp(beta1), 10 years = exp(beta1)^10 
Age.change

# Plot lowplasma against age 
ggplot(Age.pred, aes(age, lowplasma)) +
  geom_point() +
  geom_smooth(se = FALSE, linetype = "dashed") +
  geom_point(aes(y = p_hat), color = "red", size = 1) +
  geom_ribbon(aes(ymin = p.lwr, ymax = p.upr), alpha = 0.2) +
  xlab("Age") +
  ylab("Lowplasma prob") +
  labs(title = "Lowplasma prob vs age",
       caption = "red = fitted line, blue dashed = moving average") +
  theme(text = element_text(size = 14))


#Describe how the odds of having low plasma beta-carotene changes when age increases by 1 year
#Also describe how the odds changes when the age increases by 10 years, 
#EXPLAIN LIKE SHE EXPLAINS IT ON LECTURE 7 SLIDE 9.


# Age 30-31
(plasma.ageDiff[1]-plasma.ageDiff[2])

# Age 70-71
(plasma.ageDiff[3]-plasma.ageDiff[4])




# 1 c ####

# Calculate the leverage
Age.pred$v <- influence(Age)$hat


# Create a linear model and calculate the influence 
Lin1c <- lm(lowplasma~age, data = Data)
Lin1c$v_lin <- influence(Lin1c)$hat


# Cbind for future plots
leverage.age <- cbind(
  Data,
  v = Age.pred$v,
  v_lin = Lin1c$v_lin
)

# Find all the max leverage values 
Age.pred.max.lev <- subset(Age.pred, v > 0.02)
Age.pred.max.lev.shape <- 25




# Ploting the leverages against age 
ggplot(leverage.age, aes(x = age, y = v)) +
  geom_point() +
  geom_point(aes(y = v_lin), color = "blue") +
  geom_hline(yintercept = 1/nrow(Age$data)) +
  geom_hline(yintercept = 2*length(Age$coefficients)/nrow(Age$data), 
             color = "red") +
  labs(title = "Leverage vs log(Betaplasma)") +
  labs(caption = "y = 1/n (black) and 2(p+1)/n (red)") +
  theme(text = element_text(size = 18))+
  expand_limits(y = 0)

# Plot lowplasma against age 
ggplot(Age.pred, aes(age, lowplasma)) +
  geom_point() +
  geom_smooth(se = FALSE, linetype = "dashed") +
  geom_point(aes(y = p_hat), color = "red", size = 1) +
  geom_ribbon(aes(ymin = p.lwr, ymax = p.upr), alpha = 0.2) +
  geom_point(data = Age.pred.max.lev, 
             color = "red", size = 4, shape = Age.pred.max.lev.shape)+
  xlab("Age") +
  ylab("Lowplasma prob") +
  labs(title = "Lowplasma prob vs age",
       caption = "red = fitted line, blue dashed = moving average") +
  theme(text = element_text(size = 14))





# 1 d ####

# Get the standardized deviance residuals, not sure if both are standardized
# We need to check if this truly is standardized

Age.pred$devres <- influence(Age)$dev.res
Age.pred$devstd <- Age.pred$devres / sqrt(1 - Age.pred$v)

# Set the absolut value of the residuals
Age.pred$absRes <- abs(Age.pred$devres)
Age.max.absRes <- subset(Age.pred, absRes == max(absRes))
Age.max.absRes.shape <- 24

# Find all the max leverage values 
Age.pred.max.lev <- subset(Age.pred, v > 0.02)
Age.pred.max.lev.shape <- 25



# Plotting standardized deviance residuals vs age
ggplot(Age.pred, aes(x = age, y = devstd, color = plasmacat)) +
  geom_jitter(width = 1) +
  geom_point(data=Age.max.absRes, 
             aes(x=age,y=devstd), 
             color='red',
             size=3,
             shape = Age.max.absRes.shape
  )+
  geom_point(data = Age.pred.max.lev, 
             aes(x=age,y=devstd),
             color = "blue",
             size = 4,
             shape = Age.pred.max.lev.shape
  )+
  geom_hline(yintercept=c(0, 2, 3,-2 ,-3 ), linetype="dashed", color = "red") +
  labs(title = "standardized deviance vs age") +
  labs(caption = "horizontal lines at 0, +-2, +-3") +
  theme(text = element_text(size = 18)) +
  expand_limits(y = 0)

# Try to explain the systematic behaviour of the residuals.

# Do the observations with the highest leverage also have large residuals? 
# No


# Plotting abs of standardized deviance residuals vs age
ggplot(Age.pred, aes(x = age, y = abs(devstd), color = plasmacat)) +
  geom_jitter(width = 1) +
  geom_point(data=Age.max.absRes, 
             aes(x=age,y=abs(devstd)), 
             color='red',
             size=3,
             shape = Age.max.absRes.shape
  )+
  geom_point(data = Age.pred.max.lev, 
             aes(x=age,y=abs(devstd)),
             color = "blue",
             size = 4,
             shape = Age.pred.max.lev.shape
  )+
  geom_hline(yintercept=c(0, 2, 3,-2 ,-3 ), linetype="dashed", color = "red") +
  labs(title = "standardized deviance vs age") +
  labs(caption = "horizontal lines at 0, +-2, +-3") +
  theme(text = element_text(size = 18)) +
  expand_limits(y = 0)



# Plot lowplasma against age with extreme leverage and residual values
ggplot(Age.pred, aes(age, lowplasma)) +
  geom_point() +
  geom_smooth(se = FALSE, linetype = "dashed") +
  geom_point(aes(y = p_hat), color = "red", size = 1) +
  geom_point(data=Age.pred.max.lev, 
             aes(x=age,y=lowplasma), 
             color='blue',
             size=3,
             shape = Age.pred.max.lev.shape)+
  geom_ribbon(aes(ymin = p.lwr, ymax = p.upr), alpha = 0.2) +
  geom_point(data=Age.max.absRes, 
             aes(x=age,y=lowplasma), 
             color='red',
             size=3,
             shape = Age.max.absRes.shape)+
  xlab("Age") +
  ylab("Lowplasma prob") +
  labs(title = "Lowplasma prob vs age",
       caption = "red = fitted line, blue dashed = moving average") +
  theme(text = element_text(size = 14))



# 1 e ####


# Calc the cooks distance
Age.pred$cooksD <- cooks.distance(Age)

# Set the absolut value of the residuals
Age.pred$absRes <- abs(Age.pred$devres)
Age.max.absRes <- subset(Age.pred, absRes == max(absRes))
Age.max.absRes.shape <- 24

# Find all the max leverage values 
Age.pred.max.lev <- subset(Age.pred, v > 0.02)
Age.pred.max.lev.shape <- 25

# Find all the max CooksD values 
Age.pred.max.cooksD <- subset(Age.pred, cooksD > 0.02)
Age.pred.max.cooksD.shape <- 23


# Plotting cooks distance vs age 
ggplot(Age.pred, aes(x = age, y = cooksD, color = plasmacat)) +
  geom_jitter(width = 1) +
  geom_point(data=Age.pred.max.lev, 
             aes(x=age,y=cooksD), 
             color='red',
             size=3,
             shape = Age.pred.max.lev.shape)+
  geom_point(data=Age.max.absRes, 
             aes(x=age,y=cooksD), 
             color='blue',
             size=3,
             shape = Age.max.absRes.shape)+
  geom_hline(yintercept = 4/nrow(Age.pred), linetype = 2, 
             color = "red") +
  labs(title = "Cooks D vs age") +
  labs(caption = "horizontal lines at 0, +-2, +-3") +
  theme(text = element_text(size = 18)) +
  expand_limits(y = 0)

# Which observation had the largest influence? The second largest? 
# Explain why, with some help from the plot in 1.(b).
ggplot(Age.pred, aes(age, lowplasma)) +
  geom_point() +
  geom_smooth(se = FALSE, linetype = "dashed") +
  geom_point(aes(y = p_hat), color = "red", size = 1) +
  geom_point(data=Age.pred.max.lev, 
             aes(x=age,y=lowplasma), 
             color='blue',
             size=3,
             shape = Age.pred.max.lev.shape)+
  geom_ribbon(aes(ymin = p.lwr, ymax = p.upr), alpha = 0.2) +
  geom_point(data=Age.max.absRes, 
             aes(x=age,y=lowplasma), 
             color='red',
             size=3,
             shape = Age.max.absRes.shape)+
  geom_point(data=Age.pred.max.cooksD, 
             aes(x=age,y=lowplasma), 
             color='green',
             size=3,
             shape = Age.pred.max.cooksD.shape)+
  xlab("Age") +
  ylab("Lowplasma prob") +
  labs(title = "Lowplasma prob vs age",
       caption = "red = fitted line, blue dashed = moving average") +
  theme(text = element_text(size = 14))




# Part 2 ####

# 2 a ####

# Null model, UNSURE ABOUT THE FAMILY FOR A NULL MODEL
Null <-glm(lowplasma ~ 1,
                 family = "binomial",
                 data = Data)

SuperFull <-glm(lowplasma ~ age + sex + smokstat + quetelet,
                      family = "binomial",
                      data = Data)


# AIC criterion
step(Null, 
     scope = list(lower = Null, upper = SuperFull),
     direction = "forward",
     k = 2)

# Background model
Background <- glm(formula = lowplasma ~ age + quetelet + smokstat, family = "binomial", 
                        data = Data)
Background.betas = cbind("beta" = Background$coefficients,
                         confint(Background),
                         "exp(beta)" = exp(Background$coefficients),
                         exp(confint(Background))
)

Background.pred <- cbind(
  Data,
  p_hat = predict(Background, type = "response"),
  logit = predict(Background, se.fit = TRUE))
Background.pred$logit.residual.scale <- NULL

# Divide ages into 3 categories
Background.pred$agecat <- cut(Background.pred$age, breaks = c(0, 40, 55, 100))




# Beta estimates of the background model
Background.betas

# plot lowplasma vs age WHY OH WHY IS Age.pred NOT SAME AS Data??


# Plot lowplasma against age 
ggplot(Background.pred, aes(age, lowplasma)) +
  facet_wrap(~ smokstat) +
  geom_point() +
  geom_point(aes(y = p_hat, color=bmicat), size = 1) +
  xlab("Age") +
  ylab("Lowplasma prob") +
  labs(title = "Lowplasma prob vs age",
       caption = "red = fitted line, blue dashed = moving average") +
  theme(text = element_text(size = 14))


# Plot lowplasma against quetelet 
ggplot(Background.pred, aes(quetelet, lowplasma)) +
  facet_wrap(~ smokstat) +
  geom_point() +
  geom_point(aes(y = p_hat, color=agecat), size = 1) +
  xlab("quetelet") +
  ylab("Lowplasma prob") +
  labs(title = "Lowplasma prob vs age",
       caption = "red = fitted line, blue dashed = moving average") +
  theme(text = element_text(size = 14))


# Describe what happens to the probability of having a low plasma beta-carotene 
# concentra- tion when age increases, when BMI increases and when smoking ”increases” 
# and relate these changes as seen in the plots to the parameter estimates, especially 
# the sign of the β-estimates.

# 2 b ####


# leverage, the standardised deviance residuals and Cook’s distance
Background.pred$v <- influence(Background)$hat
Background.pred$devres <- influence(Background)$dev.res
Background.pred$devstd <- Background.pred$devres / sqrt(1 - Background.pred$v)

Background.pred.resMax <- subset(Background.pred, abs(devstd) > 2)

Background.pred$cooksD <- cooks.distance(Background)




# Ploting the leverages 
ggplot(Background.pred, aes(x = age, y = v, color=bmicat)) +
  facet_wrap(~ smokstat) +
  geom_jitter(width = 1) +
  geom_hline(yintercept = 1/nrow(Background$data)) +
  geom_hline(yintercept = 2*length(Background$coefficients)/nrow(Background$data), 
             color = "red") +
  labs(title = "Leverage vs log(Betaplasma)") +
  labs(caption = "y = 1/n (black) and 2(p+1)/n (red)") +
  theme(text = element_text(size = 18))+
  expand_limits(y = 0)


# Ploting the leverages 
ggplot(Background.pred, aes(x = quetelet, y = v, color=agecat)) +
  facet_wrap(~ smokstat) +
  geom_jitter(width = 1) +
  geom_hline(yintercept = 1/nrow(Background$data)) +
  geom_hline(yintercept = 2*length(Background$coefficients)/nrow(Background$data), 
             color = "red") +
  labs(title = "Leverage vs log(Betaplasma)") +
  labs(caption = "y = 1/n (black) and 2(p+1)/n (red)") +
  theme(text = element_text(size = 18))+
  expand_limits(y = 0)


# What kind of combination of age, quetelet and smoking gives the largest leverage values?


# Plotting standardized deviance vs AGE
ggplot(Background.pred, aes(x = age, y = devstd, color = plasmacat)) +
  facet_wrap(~ smokstat) +
  geom_jitter(width = 1) +
  geom_hline(yintercept=c(0, 2, 3,-2 ,-3 ), linetype="dashed", color = "red") +
  labs(title = "standardized deviance vs age") +
  labs(caption = "horizontal lines at 0, +-2, +-3") +
  theme(text = element_text(size = 18)) +
  expand_limits(y = 0)

# Plotting standardized deviance vs QUETELET
ggplot(Background.pred, aes(x = quetelet, y = devstd, color = agecat)) +
  facet_wrap(~ smokstat) +
  geom_jitter(width = 1) +
  geom_hline(yintercept=c(0, 2, 3,-2 ,-3 ), linetype="dashed", color = "red") +
  labs(title = "standardized deviance vs age") +
  labs(caption = "horizontal lines at 0, +-2, +-3") +
  theme(text = element_text(size = 18)) +
  expand_limits(y = 0)

# DOIT identify all observations where the residual is larger than ±2.



ggplot(Background.pred, aes(x = age, y = cooksD, color = plasmacat)) +
  facet_wrap(~ smokstat) +
  geom_jitter(width = 1) +
  geom_point(data=Background.pred.resMax, 
             aes(x=age,y=cooksD), 
             color='blue',
             size=3,
             shape = Age.pred.max.lev.shape) +
  geom_hline(yintercept = 4/nrow(Age.pred), linetype = 2, 
             color = "red") +
  labs(title = "Cooks D vs age") +
  labs(caption = "horizontal lines at 0, +-2, +-3") +
  theme(text = element_text(size = 18)) +
  expand_limits(y = 0)

# Plotting cooks distance vs QUETELET WE NEED MORE HORIZONTAL LINES.... 
ggplot(Background.pred, aes(x = quetelet, y = cooksD, color = agecat)) +
  facet_wrap(~ smokstat) +
  geom_jitter(width = 1) +
  geom_point(data=Background.pred.resMax, 
             aes(x=quetelet,y=cooksD), 
             color='blue',
             size=3,
             shape = Age.pred.max.lev.shape) +
  geom_hline(yintercept = 4/nrow(Age.pred), linetype = 2, 
             color = "red") +
  labs(title = "Cooks D vs quetelet") +
  labs(caption = "horizontal lines at 0, +-2, +-3") +
  theme(text = element_text(size = 18)) +
  expand_limits(y = 0)



# Plot lowplasma against age 
ggplot(Background.pred, aes(age, lowplasma)) +
  facet_wrap(~ smokstat) +
  geom_point() +
  geom_point(data=Background.pred.resMax, 
             aes(x=age,y=lowplasma), 
             color='blue',
             size=3,
             shape = Age.pred.max.lev.shape) +
  geom_point(data=Background.pred.resMax, 
             aes(x=age,y=p_hat), 
             color='blue',
             size=3,
             shape = Age.pred.max.lev.shape) +
  geom_point(aes(y = p_hat, color=bmicat), size = 1) +
  xlab("Age") +
  ylab("Lowplasma prob") +
  labs(title = "Lowplasma prob vs age",
       caption = "red = fitted line, blue dashed = moving average") +
  theme(text = element_text(size = 14))


# Plot lowplasma against quetelet 
ggplot(Background.pred, aes(quetelet, lowplasma)) +
  facet_wrap(~ smokstat) +
  geom_point(data=Background.pred.resMax, 
             aes(x=quetelet,y=lowplasma), 
             color='blue',
             size=3,
             shape = Age.pred.max.lev.shape) +
  geom_point(data=Background.pred.resMax, 
             aes(x=quetelet,y=p_hat), 
             color='blue',
             size=3,
             shape = Age.pred.max.lev.shape) +
  geom_point() +
  geom_point(aes(y = p_hat, color=agecat), size = 1) +
  xlab("quetelet") +
  ylab("Lowplasma prob") +
  labs(title = "Lowplasma prob vs quetelet",
       caption = "red = fitted line, blue dashed = moving average") +
  theme(text = element_text(size = 14))


# 2 c ####
AllDiet <- glm(lowplasma ~ vituse + calories + fat + fiber + alcohol + cholesterol + betadiet
                        , family ="binomial", data = Data)


#Backward AIC
step(AllDiet)

Diet <- glm(formula = lowplasma ~ vituse + calories + fiber + betadiet, 
                 family = "binomial", data = Data)

Diet.betas = cbind("beta" = Diet$coefficients,
                        confint(Diet),
                        "exp(beta)" = exp(Diet$coefficients),
                        exp(confint(Diet))
)

bic <- BIC(Null, Age, Background, Diet)
aic <- AIC(Null, Age, Background, Diet)
(collect.AIC <- data.frame(aic, bic))


# pseudo R2
# Null model: ln L(b0)
(lnL0 <- logLik(Null)[1])

(R2CS.max <- 1 - (exp(lnL0))^(2/nrow(Data)))


collect.AIC$loglik <- 
  c(logLik(Null)[1],
    logLik(Age)[1],
    logLik(Background)[1],
    logLik(Diet)[1])

# calculate R2_McF;
collect.AIC$R2McF <- 1 - collect.AIC$loglik/lnL0
# calculate R2_McF,adj. Note that p+1 = df (and df.1):
collect.AIC$R2McF.adj <- 1 - (collect.AIC$loglik - (collect.AIC$df - 1)/2)/lnL0
# calculate R2_CS:
collect.AIC$R2CS <- 1 - (exp(lnL0 - collect.AIC$loglik))^(2/nrow(Data))
# Calculate R2_N:
collect.AIC$R2N <- collect.AIC$R2CS/R2CS.max


round(100*collect.AIC[, c("R2McF", "R2McF.adj", "R2CS", "R2N")], digits = 1)




# 2 d ####
"""
SupersSayanMegaUlti <- glm (lowplasma ~ vituse + calories + fat + fiber + alcohol + cholesterol + betadiet
                               + age + sex + smokstat + quetelet + vituse*calories+vituse*fat+vituse*alcohol+ vituse*fiber+
                              vituse*cholesterol+vituse*betadiet+vituse*age+vituse*sex+vituse*smokstat+
                              vituse*quetelet+calories*fat+calories*fiber + calories*alcohol+
                              calories*cholesterol+calories*betadiet+calories*age+calories*sex+
                              calories*smokstat+calories*quetelet+fat*fiber+fat*alcohol+fat*cholesterol+
                              fat*betadiet+fat*age+fat*sex+fat*quetelet+fiber*alcohol+fiber*cholesterol+
                              fiber*betadiet+fiber*age+fiber*sex+fiber*smokstat+fiber*quetelet+
                              alcohol*cholesterol+alcohol*betadiet+alcohol*age+alcohol*sex+
                              alcohol*smokstat+alcohol*quetelet+cholesterol*betadiet+cholesterol*age+
                              cholesterol*sex+cholesterol*smokstat+cholesterol*quetelet+
                              betadiet*age+betadiet*sex+betadiet*smokstat+betadiet*quetelet+
                              age*sex+age*smokstat+age*quetelet+sex*smokstat+sex*quetelet+
                              smokstat*quetelet, family ="binomial", data = Data)

"""
SupersSayanMegaUlti <- glm (lowplasma ~ vituse + calories + fat + fiber + alcohol + cholesterol + betadiet
                            + age + sex + smokstat + quetelet, family ="binomial", data = Data)


step(Diet, 
     scope = list(lower = Null, upper = SupersSayanMegaUlti),
     direction = "both", k = 2)

stepAIC = glm(formula = lowplasma ~ vituse + calories + fiber + betadiet + 
                quetelet + age + smokstat, family = "binomial", data = Data)

#stepAIC <- glm(formula = lowplasma ~ vituse + calories + fiber + betadiet + 
#                 quetelet + age + smokstat, family = "binomial", data = Data)

step(Diet, 
     scope = list(lower = Null, upper = SupersSayanMegaUlti),
     direction = "both", k = log(nrow(Data)))

stepBIC <- glm(formula = lowplasma ~ vituse + betadiet + quetelet + age, 
               family = "binomial", data = Data)


(AIC.models = cbind(" " = "AIC value",
                    "Age model" = Age$aic,
                    "Diet model" = Diet$aic,
                    "Background model" = Background$aic,
                    "stepAIC model" = stepAIC$aic,
                    "stepBIC" = stepBIC$aic))

BIC2d <- BIC(Age, Background, Diet, stepAIC, stepBIC)
AIC2d <- AIC(Age, Background, Diet, stepAIC, stepBIC)

(collect.AIC2d <- data.frame(AIC2d, BIC2d))
collect.AIC2d$loglik <- 
  c(logLik(Age)[1],
    logLik(Background)[1],
    logLik(Diet)[1],
    logLik(stepAIC)[1],
    logLik(stepBIC)[1])
# calculate R2_McF;
collect.AIC2d$R2McF <- 1 - collect.AIC2d$loglik/lnL0
# calculate R2_McF,adj. Note that p+1 = df (and df.1):
collect.AIC2d$R2McF.adj <- 1 - (collect.AIC2d$loglik - (collect.AIC2d$df - 1))/lnL0
# calculate R2_CS:
collect.AIC2d$R2CS <- 1 - (exp(lnL0 - collect.AIC2d$loglik))^(2/nrow(Data))
# Calculate R2_N:
collect.AIC2d$R2N <- collect.AIC2d$R2CS/R2CS.max

(collect.AIC2d)

Final = stepAIC
Final.betas = cbind("beta" = Final$coefficients,
                    confint(Final),
                    "exp(beta)" = exp(Final$coefficients),
                    exp(confint(Final))
)



#Part 3 ####

# 3 a ####

# Predict probability for the models
p_hat <- cbind(
  Data,
  p.Age = predict(Age, type = "response"),
  p.Background = predict(Background, type = "response"),
  p.Diet = predict(Diet, type = "response"),
  p.Final = predict(Final, type = "response"))
head(p_hat)



# Predict Y-hat for the models.
p_hat$y_hat.Age <- as.numeric(p_hat$p.Age > 0.5)
p_hat$y_hat.Background <- as.numeric(p_hat$p.Background > 0.5)
p_hat$y_hat.Diet <- as.numeric(p_hat$p.Diet > 0.5)
p_hat$y_hat.Final <- as.numeric(p_hat$p.Final > 0.5)
head(p_hat)

(row.01 <- table(Data$lowplasma))

# Confusion matrix, specificity, sensitivity and accuracy for the models 
(col.01.Age <- table(p_hat$y_hat.Age)) # All the predictions are above 0.5 --> predicted ones
confusion.Age <-matrix(c(0,0,80,235),ncol=2)
colnames(confusion.Age) <- c("Pred 0", "Pred 1") 
rownames(confusion.Age) <- c("Real 0", "Real 1") 
(confusion.Age <- as.table(confusion.Age))
(specificity.Age <- confusion.Age[1, 1] / row.01[1])
(sensitivity.Age <- confusion.Age[2, 2] / row.01[2])
(accuracy.Age <- sum(diag(confusion.Age)) / sum(confusion.Age))
(precision.Age <- confusion.Age[2, 2] / col.01.Age)


(col.01.Background <- table(p_hat$y_hat.Background))
(confusion.Background <- table(p_hat$lowplasma, p_hat$y_hat.Background))
(specificity.Background <- confusion.Background[1, 1] / row.01[1])
(sensitivity.Background <- confusion.Background[2, 2] / row.01[2])
(accuracy.Background <- sum(diag(confusion.Background)) / sum(confusion.Background))
(precision.Background <- confusion.Background[2, 2] / col.01.Background[2])


(col.01.Diet <- table(p_hat$y_hat.Diet))
(confusion.Diet <- table(p_hat$lowplasma, p_hat$y_hat.Diet))
(specificity.Diet <- confusion.Diet[1, 1] / row.01[1])
(sensitivity.Diet <- confusion.Diet[2, 2] / row.01[2])
(accuracy.Diet <- sum(diag(confusion.Diet)) / sum(confusion.Diet))
(precision.Diet <- confusion.Diet[2, 2] / col.01.Diet[2])


(col.01.Final <- table(p_hat$y_hat.Final))
(confusion.Final <- table(p_hat$lowplasma, p_hat$y_hat.Final))
(specificity.Final <- confusion.Final[1, 1] / row.01[1])
(sensitivity.Final <- confusion.Final[2, 2] / row.01[2])
(accuracy.Final <- sum(diag(confusion.Final)) / sum(confusion.Final))
(precision.Final <- confusion.Final[2, 2] / col.01.Final[2])



# 3 b ####

# ROC-curves for the models
roc.Age <- roc(lowplasma ~ p.Age, data = p_hat)
roc.df.Age <- coords(roc.Age, transpose = FALSE)
roc.df.Age$Model <- "Age"

roc.Background <- roc(lowplasma ~ p.Background, data = p_hat)
roc.df.Background <- coords(roc.Background, transpose = FALSE)
roc.df.Background$Model <- "Background"

roc.Diet <- roc(lowplasma ~ p.Diet, data = p_hat)
roc.df.Diet <- coords(roc.Diet, transpose = FALSE)
roc.df.Diet$Model <- "Diet"

roc.Final <- roc(lowplasma ~ p.Final, data = p_hat)
roc.df.Final <- coords(roc.Final, transpose = FALSE)
roc.df.Final$Model <- "Final"

roc.df <- rbind(roc.df.Age, roc.df.Background, roc.df.Diet, roc.df.Final)


# Plot all the curves, in different colors:
ggplot(roc.df, aes(specificity, sensitivity,
                   color = Model)) +
  geom_path(size = 1) +
  coord_fixed() +       # square plotting area
  scale_x_reverse() +   
  labs(title = "ROC-curves for all models") +
  theme(text = element_text(size = 20))

# AUC-values and their confidence intervals
(ci.Age <- ci(roc.Age))
(ci.Background <- ci(roc.Background))
(ci.Diet  <- ci(roc.Diet))
(ci.Final <- ci(roc.Final))

# Put in matrix for display purposes.
AllAUC <- matrix(c(ci.Age[1], ci.Background[1], ci.Diet[1], ci.Final[1],
                   ci.Age[3], ci.Background[3], ci.Diet[3], ci.Final[3],
                   ci.Age[2], ci.Background[2], ci.Diet[2], ci.Final[2]), ncol=3)
colnames(AllAUC) <- c("lower", "upper", "AUC")
rownames(AllAUC) <- c("Age", "Background", "Diet", "Final")

(AllAUC)


# Compare AUCs with final model:
roc.test(roc.Age, roc.Final)          # Final is better
roc.test(roc.Background, roc.Final)   # Final is better
roc.test(roc.Diet, roc.Final)         # Final is better, really close to normal 
                                      # distribution (Z=1.96) (don't think this 
                                      # has any relevance though)

# Compare AUCs between other models
roc.test(roc.Age, roc.Background)     # Background is better
roc.test(roc.Age, roc.Diet)           # Diet is better
roc.test(roc.Diet, roc.Background)    # Both models are pretty much equally good
 

# 3 c ####

# Manually testing to find cutoff-values for the models
cutoff.Age.p <- 0.57
roc.df.Age[roc.df.Age$sensitivity > cutoff.Age.p & 
             roc.df.Age$specificity > cutoff.Age.p, ]
# Age: 0.57 (row 33)

cutoff.Background.p <- 0.655
roc.df.Background[roc.df.Background$sensitivity > cutoff.Background.p & 
                    roc.df.Background$specificity > cutoff.Background.p, ]
# Background: 0.655 (row 136)

cutoff.Diet.p <- 0.674
roc.df.Diet[roc.df.Diet$sensitivity > cutoff.Diet.p & 
              roc.df.Diet$specificity > cutoff.Diet.p, ]
# Diet: 0.674 (row 130)

cutoff.Final.p <- 0.706
roc.df.Final[roc.df.Final$sensitivity > cutoff.Final.p & 
               roc.df.Final$specificity > cutoff.Final.p, ]
# Final: 0.706 (row 128)



# Redo confusion matrices etc but with cutoff values........
p_hat$y_hat.new.Age <- as.numeric(p_hat$p.Age > cutoff.Age.p)
p_hat$y_hat.new.Background <- as.numeric(p_hat$p.Background > cutoff.Background.p)
p_hat$y_hat.new.Diet <- as.numeric(p_hat$p.Diet > cutoff.Diet.p)
p_hat$y_hat.new.Final <- as.numeric(p_hat$p.Final > cutoff.Final.p)


(row.01 <- table(Data$lowplasma))

(col.01.new.Age <- table(p_hat$y_hat.new.Age))
(confusion.new.Age <- table(p_hat$lowplasma, p_hat$y_hat.new.Age))
(specificity.new.Age <- confusion.new.Age[1, 1] / row.01[1])
(sensitivity.new.Age <- confusion.new.Age[2, 2] / row.01[2])
(accuracy.new.Age <- sum(diag(confusion.new.Age)) / sum(confusion.new.Age))
(precision.new.Age <- confusion.new.Age[2, 2] / col.01.new.Age[2])

(col.01.new.Background <- table(p_hat$y_hat.new.Background))
(confusion.new.Background <- table(p_hat$lowplasma, p_hat$y_hat.new.Background))
(specificity.new.Background <- confusion.new.Background[1, 1] / row.01[1])
(sensitivity.new.Background <- confusion.new.Background[2, 2] / row.01[2])
(accuracy.new.Background <- sum(diag(confusion.new.Background)) / sum(confusion.new.Background))
(precision.new.Background <- confusion.new.Background[2, 2] / col.01.new.Background[2])

(col.01.new.Diet <- table(p_hat$y_hat.Diet))
(confusion.new.Diet <- table(p_hat$lowplasma, p_hat$y_hat.Diet))
(specificity.new.Diet <- confusion.Diet[1, 1] / row.01[1])
(sensitivity.new.Diet <- confusion.Diet[2, 2] / row.01[2])
(accuracy.new.Diet <- sum(diag(confusion.Diet)) / sum(confusion.Diet))
(precision.new.Diet <- confusion.Diet[2, 2] / col.01.Diet[2])

(col.01.new.Final <- table(p_hat$y_hat.new.Final))
(confusion.new.Final <- table(p_hat$lowplasma, p_hat$y_hat.new.Final))
(specificity.new.Final <- confusion.new.Final[1, 1] / row.01[1])
(sensitivity.new.Final <- confusion.new.Final[2, 2] / row.01[2])
(accuracy.new.Final <- sum(diag(confusion.new.Final)) / sum(confusion.new.Final))
(precision.new.Final <- confusion.new.Final[2, 2] / col.01.new.Final[2])


# Create matrices to compare ssap with and without cutoff
Old_SSAP <- matrix(c(specificity.Age, specificity.Background, specificity.Diet, specificity.Final,
                                sensitivity.Age, sensitivity.Background, sensitivity.Diet, sensitivity.Final,
                                accuracy.Age, accuracy.Background, accuracy.Diet, accuracy.Final,
                                precision.Age, precision.Background, precision.Diet, precision.Final), ncol=4)

colnames(Old_SSAP) <- c("Specificity", "Sensitivity", "Accuracy", "Precision")
rownames(Old_SSAP) <- c("Age", "Background", "Diet", "Final")
(Old_SSAP)

New_SSAP <- matrix(c(specificity.new.Age, specificity.new.Background, specificity.new.Diet, specificity.new.Final,
                                sensitivity.new.Age, sensitivity.new.Background, sensitivity.new.Diet, sensitivity.new.Final,
                                accuracy.new.Age, accuracy.new.Background, accuracy.new.Diet, accuracy.new.Final,
                                precision.new.Age, precision.new.Background, precision.new.Diet, precision.new.Final), ncol=4)

colnames(New_SSAP) <- c("Specificity", "Sensitivity", "Accuracy", "Precision")
rownames(New_SSAP) <- c("Age", "Background", "Diet", "Final")
(New_SSAP)

# We lose some sensitivity and precision for increased specificity and accuracy
# Note that diet remains unchanged (why doe?)

# 3 d ####

pred.sort <- p_hat[order(p_hat$p.Age), ]
pred.sort$rank <- seq(1, nrow(pred.sort))
head(pred.sort)


############## 3 d, LADE TILL MEN BEH?VS KANSKE INTE ################

n <- nrow(pred.sort)
g <- 10
ng <- n/g

ggplot(pred.sort, aes(rank, p.Age)) +
  geom_point() +
  geom_jitter(aes(y = lowplasma), height = 0.01) +
  geom_vline(xintercept = seq(ng, nrow(pred.sort) - ng, ng)) +
  labs(title = "Age model: Estimated probabilities by increasing size",
       caption = "g = 10 groups",
       x = "(i) = 1,...,n", y = "p-hat") +
  theme(text = element_text(size = 14))
#__________________________________________________________



############ 3 d, FOR THE REPORT, TRY DIFFERENT NUMBER OF GROUPS FOR EACH ONE #######
# Hosmer-Lemeshow
length(Age$coefficients) # = p+1 = 2
Age_groups = 8 # g >= p+2 = 3   (up to 8 okay)
(HL.Age <- hoslem.test(pred.sort$lowplasma, pred.sort$p.Age, g = Age_groups))

# Collect the data in a useful form for plotting.
# Expected value should be > 0.05, else g to large.
(HL.df.Age <- data.frame(group = seq(1, Age_groups),
                         Obs0 = HL.Age$observed[, 1],
                         Obs1 = HL.Age$observed[, 2],
                         Exp0 = HL.Age$expected[, 1],
                         Exp1 = HL.Age$expected[, 2]))

ggplot(HL.df.Age, aes(x = group)) +
  geom_line(aes(y = Obs0, linetype = "observed", color = "Y = 0"), size = 1) +
  geom_line(aes(y = Obs1, linetype = "observed", color = "Y = 1"), size = 1) +
  geom_line(aes(y = Exp0, linetype = "expected", color = "Y = 0"), size = 1) +
  geom_line(aes(y = Exp1, linetype = "expected", color = "Y = 1"), size = 1) +
  labs(title = "Age model: Observed and expected in each group",
       y = "number of observations") +
  scale_x_continuous(breaks = seq(1, 11)) +
  theme(text = element_text(size = 14))


# Background model

length(Background$coefficients) # = p+1 = 5
Back_groups = 6 # g >= p+2 = 6 (larger bad exp)
(HL.Background <- hoslem.test(pred.sort$lowplasma, pred.sort$p.Background, 
                              g = Back_groups))

(HL.df.Background <- data.frame(group = seq(1, Back_groups),
                                Obs0 = HL.Background$observed[, 1],
                                Obs1 = HL.Background$observed[, 2],
                                Exp0 = HL.Background$expected[, 1],
                                Exp1 = HL.Background$expected[, 2]))

ggplot(HL.df.Background, aes(group)) +
  geom_line(aes(y = Obs0, linetype = "observed", color = "Y = 0"), size = 1) +
  geom_line(aes(y = Obs1, linetype = "observed", color = "Y = 1"), size = 1) +
  geom_line(aes(y = Exp0, linetype = "expected", color = "Y = 0"), size = 1) +
  geom_line(aes(y = Exp1, linetype = "expected", color = "Y = 1"), size = 1) +
  labs(title = "Background model: Observed and expected in each group",
       y = "number of observations") +
  scale_x_continuous(breaks = seq(1, 10)) +
  theme(text = element_text(size = 14))

# Diet model

length(Diet$coefficients) # = p+1 = 5
Diet_groups = 6 #g <= p+2 = 6 (larger bad exp)

(HL.Diet <- hoslem.test(pred.sort$lowplasma, pred.sort$p.Diet, 
                        g = Diet_groups))

(HL.df.Diet <- data.frame(group = seq(1, Diet_groups),
                          Obs0 = HL.Diet$observed[, 1],
                          Obs1 = HL.Diet$observed[, 2],
                          Exp0 = HL.Diet$expected[, 1],
                          Exp1 = HL.Diet$expected[, 2]))

ggplot(HL.df.Diet, aes(group)) +
  geom_line(aes(y = Obs0, linetype = "observed", color = "Y = 0"), size = 1) +
  geom_line(aes(y = Obs1, linetype = "observed", color = "Y = 1"), size = 1) +
  geom_line(aes(y = Exp0, linetype = "expected", color = "Y = 0"), size = 1) +
  geom_line(aes(y = Exp1, linetype = "expected", color = "Y = 1"), size = 1) +
  labs(title = "Diet model: Observed and expected in each group",
       y = "number of observations") +
  scale_x_continuous(breaks = seq(1, 12)) +
  theme(text = element_text(size = 14))



# Final model
length(Final$coefficients) # = p+1 = 9
Final_groups = 10 # g <= 10 (larger bad exp)

(HL.Final <- hoslem.test(pred.sort$lowplasma, pred.sort$p.Final, 
                         g = Final_groups))

(HL.df.Final <- data.frame(group = seq(1, Final_groups),
                           Obs0 = HL.Final$observed[, 1],
                           Obs1 = HL.Final$observed[, 2],
                           Exp0 = HL.Final$expected[, 1],
                           Exp1 = HL.Final$expected[, 2]))

ggplot(HL.df.Final, aes(group)) +
  geom_line(aes(y = Obs0, linetype = "observed", color = "Y = 0"), size = 1) +
  geom_line(aes(y = Obs1, linetype = "observed", color = "Y = 1"), size = 1) +
  geom_line(aes(y = Exp0, linetype = "expected", color = "Y = 0"), size = 1) +
  geom_line(aes(y = Exp1, linetype = "expected", color = "Y = 1"), size = 1) +
  labs(title = "Final model: Observed and expected in each group",
       y = "number of observations") +
  scale_x_continuous(breaks = seq(1, 12)) +
  theme(text = element_text(size = 14))

