
library(ggplot2)
library(GGally)
library(pROC)
library(ResourceSelection)

plasma <- read.delim("C:/Users/jluka/R/LLRlabs/data/plasma.txt")
plasma$sex <- factor(plasma$sex,
                      levels = c(1, 2),
                      labels = c("Male", "Female"))
plasma$smokstat <- factor(plasma$smokstat,
                           levels = c(1,2,3),
                           labels = c("Never", "Former", "Current"))
plasma$bmicat <- factor(plasma$bmicat,
                         levels = c(1,2,3,4),
                         labels = c("Underweight", "Normal", "Overweight", "Obese"))
plasma$vituse <- factor(plasma$vituse,
                        levels = c(1,2,3),
                        labels = c("Yes", "Sometimes", "No"))
plasma$bmicat <- relevel(plasma$bmicat, "Normal")
plasma$sex <- relevel(plasma$sex, "Female")


#Part 0.

#molar mass for beta-carotene is 536.8726 g/mol
# 1 umol/l = 0.1 umol/dl
# 0.42 umol/dl = 4.2 umol/l
# according to this https://www.researchgate.net/post/How_can_I_convert_umol_L_to_ng_ml
# 4.2 umol/l we have 4.2*536.8726 = 2254.865 ng/ml 
# but this is 10 times larger than the upper quartile??? 
# also http://www.scymed.com/en/smnxtb/tbcbdch1.htm together with http://www.endmemo.com/sconvert/ug_dlng_ml.php 
# says that its 2254.4?? which is still 10 times larger than the upper quartile 
quantile(plasma$betaplasma)

#0.(b)
a <- 225.4865 #2254.865
plasma$lowplasma <- as.numeric(plasma$betaplasma < a)

plasma$plasmacat <- factor(plasma$lowplasma,
                           levels = c(0, 1),
                           labels = c("high", "low"))

(LowConcentration <- length(which(plasma$lowplasma == 1)))
(HighConcentration <- length(which(plasma$lowplasma == 0)))

#1 ####

#1.(a)
#Use the numbers in the table to estimate the probabilities and the corresponding odds for
#having low plasma beta-carotene for each of the smoking categories. 
LowPlasmaTable <- table(plasma$smokstat, plasma$lowplasma)

#Smoker     High Plasma   Low Plasma
#Never      48            109
#Former     29            86
#Current    3             40

LowPlasmaTable <- cbind(LowPlasmaTable,
                        probabilities = c(109/(48+109), 86/(29+86), 40/(3+40)))
LowPlasmaTable <- cbind(LowPlasmaTable,
                        odds = c(0.6942675/(1-0.6942675), 0.7478261/(1-0.7478261), 0.9302326/(1-0.9302326)))
LowPlasmaTable <- cbind(LowPlasmaTable,
                        oddsRatios = c(1,2.965517/2.270833, 13.333342/2.270833))


LowPlasmaSmoke <- glm(lowplasma ~ smokstat, family = "binomial", data = plasma)
(LowPlasmaSmoke.sum <- summary(LowPlasmaSmoke))
(BetaEstimates <- LowPlasmaSmoke.sum$coefficients)
(ExpBetaEstimates <- exp(LowPlasmaSmoke.sum$coefficients))
(ExpConfInt <- exp(confint(LowPlasmaSmoke)))

#express the odds and the probabilities for each of the categories as functions of the beta-parameters
#lecture 7 slide 7
#p_1 = 2.270833/(1+2.270833) = exp(beta_intercept)/(1+exp(beta_intercept))
#p_2 = 2.270833*1.305916/(1+2.270833*1.305916) = exp(beta_intercept+beta_former)/(1+exp(beta_intercept+beta_former))
#p_3 = 2.270833*5.871560/(1+2.270833*5.871560) = exp(beta_intercept+beta_current)/(1+exp(beta_intercept+beta_current))



lowplasma.pred <- cbind(
  plasma,
  phat = predict(LowPlasmaSmoke, type = "response"))


lowplasma.pred <- cbind(
  lowplasma.pred,
  logit = predict(LowPlasmaSmoke, se.fit = TRUE))
head(lowplasma.pred)
# An unnecessary variable:
lowplasma.pred$logit.residual.scale <- NULL

# Calculate confidence intervals for the log odds####
# standard normal quantile:
(lambda <- qnorm(1 - 0.05/2))
lowplasma.pred$logit.lwr <- lowplasma.pred$logit.fit - lambda*lowplasma.pred$logit.se.fit
lowplasma.pred$logit.upr <- lowplasma.pred$logit.fit + lambda*lowplasma.pred$logit.se.fit
head(lowplasma.pred)

# transform the log-odds intervals into C.I. for odds####
lowplasma.pred$odds.lwr <- exp(lowplasma.pred$logit.lwr)
lowplasma.pred$odds.upr <- exp(lowplasma.pred$logit.upr)
head(lowplasma.pred)

# transform the odds intervals into C.I. for p####
lowplasma.pred$p.lwr <- lowplasma.pred$odds.lwr/(1 + lowplasma.pred$odds.lwr)
lowplasma.pred$p.upr <- lowplasma.pred$odds.upr/(1 + lowplasma.pred$odds.upr)
head(lowplasma.pred)

#Use the model to estimate the probability of having a low plasma beta-carotene concentration
#for each of the smoking categories, together with 95 % confidence intervals.
(p_1_hat <- lowplasma.pred$phat[1])
(p_2_hat <- lowplasma.pred$phat[2])
(p_3_hat <- lowplasma.pred$phat[39])

(ConfInt.p_1 <- c(lowplasma.pred$p.lwr[1], lowplasma.pred$p.upr[1]))
(ConfInt.p_2 <- c(lowplasma.pred$p.lwr[2], lowplasma.pred$p.upr[2]))
(ConfInt.p_3 <- c(lowplasma.pred$p.lwr[39], lowplasma.pred$p.upr[39]))

summary(LowPlasmaSmoke)$coefficients
#Using Wald test:
#H_0: beta_1 = 0, test statistic is (\hat{beta_1}-beta_1)/d(\hat{beta_1}) where the denominator is the standard_error
#Under the null hypothesis the distribution of the test statistic is N(0,1) and we should reject 
#H_0 at significance level \alpha if |\hat{beta_1}-0|/d(\hat{beta_1}) > \lambda_{\alpha /2}
#same for beta_2 but where we replace beta_1 with beta_2 in the above.
#smokstatFormer is not significant as the z-vale 0.967412 is larger than lambda_{\alpha /2}=1.96


#1.(b)
ggplot(data = plasma, 
       aes(x = age, y = lowplasma)) +
  geom_point(size = 3) +
  geom_hline(yintercept = 0) +
  geom_smooth() + 
  xlab("age") +
  ylab("lowplasma") +
  #labs(tag = "betaplasma") +
  labs(title = "lowplasma vs age") +
  theme(text = element_text(size = 18))

LowPlasmaAge <- glm(lowplasma ~ age, family = "binomial", data = plasma)
(LowPlasmaAge.sum <- summary(LowPlasmaAge))
(LowPlasmaAge.beta0 <- LowPlasmaAge.sum$coefficients[1])
(LowPlasmaAge.beta1 <- LowPlasmaAge.sum$coefficients[2])
(ExpLowPlasmaAge.beta0 <- exp(LowPlasmaAge.sum$coefficients[1]))
(ExpLowPlasmaAge.beta1 <- exp(LowPlasmaAge.sum$coefficients[2]))
(ConfIntLowPlasmaAge <- confint(LowPlasmaAge))

#Using a Wald test as in 1.(a) we reject the null hypothesis that beta_1 (age) = 0 since 
#the p-value is 0.00154, which can also be seen from the confidence interval of beta_1 (age) since 0 is not inside the CI




#Describe how the odds of having low plasma beta-carotene changes when age increases by 1 year
#Also describe how the odds changes when the age increases by 10 years, 
#EXPLAIN LIKE SHE EXPLAINS IT ON LECTURE 7 SLIDE 9.

#estimate the change and calculate a 95 % confidence interval.
(exp(LowPlasmaAge.beta1)) #the odds decreases with 2.81611% each year
(exp(LowPlasmaAge.beta1))^10 #the odds decreases with 24.8476%
(TenYearCILowPlasmaAge <- (exp(confint(LowPlasmaAge)))^10)


#Plot lowplasma against age together with the predicted probabilities, and a 95 % confidence interval.

lowplasmaAge.pred <- cbind(
  plasma,
  phat = predict(LowPlasmaAge, type = "response"))


lowplasmaAge.pred <- cbind(
  lowplasmaAge.pred,
  logit = predict(LowPlasmaAge, se.fit = TRUE))
head(lowplasmaAge.pred)
# An unnecessary variable:
lowplasmaAge.pred$logit.residual.scale <- NULL

# Calculate confidence intervals for the log odds####
# standard normal quantile:
(lambda <- qnorm(1 - 0.05/2))
lowplasmaAge.pred$logit.lwr <- lowplasmaAge.pred$logit.fit - lambda*lowplasmaAge.pred$logit.se.fit
lowplasmaAge.pred$logit.upr <- lowplasmaAge.pred$logit.fit + lambda*lowplasmaAge.pred$logit.se.fit
head(lowplasma.pred)

# transform the log-odds intervals into C.I. for odds####
lowplasmaAge.pred$odds.lwr <- exp(lowplasmaAge.pred$logit.lwr)
lowplasmaAge.pred$odds.upr <- exp(lowplasmaAge.pred$logit.upr)
head(lowplasmaAge.pred)

# transform the odds intervals into C.I. for p####
lowplasmaAge.pred$p.lwr <- lowplasmaAge.pred$odds.lwr/(1 + lowplasmaAge.pred$odds.lwr)
lowplasmaAge.pred$p.upr <- lowplasmaAge.pred$odds.upr/(1 + lowplasmaAge.pred$odds.upr)
head(lowplasmaAge.pred)

(plot.p <- ggplot(lowplasmaAge.pred, aes(age, lowplasma)) +
  geom_point() +
  geom_smooth(se = FALSE, linetype = "dashed") +
  geom_line(aes(y = phat), color = "red", size = 1) +
  geom_ribbon(aes(ymin = p.lwr, ymax = p.upr), alpha = 0.2) +
  xlab("age") +
  ylab("low plasma") +
  labs(title = "High plasma (=0) or low plasma (=1) vs age",
       caption = "red = fitted line, with 95% confidence interval, blue dashed = moving average") +
  theme(text = element_text(size = 14)))

(Probability71year <- (ExpLowPlasmaAge.beta0*(ExpLowPlasmaAge.beta1)^71)/(1+ExpLowPlasmaAge.beta0*(ExpLowPlasmaAge.beta1)^71))
(Probability70year <- (ExpLowPlasmaAge.beta0*(ExpLowPlasmaAge.beta1)^70)/(1+ExpLowPlasmaAge.beta0*(ExpLowPlasmaAge.beta1)^70))
(Probability31year <- (ExpLowPlasmaAge.beta0*(ExpLowPlasmaAge.beta1)^31)/(1+ExpLowPlasmaAge.beta0*(ExpLowPlasmaAge.beta1)^31))
(Probability30year <- (ExpLowPlasmaAge.beta0*(ExpLowPlasmaAge.beta1)^30)/(1+ExpLowPlasmaAge.beta0*(ExpLowPlasmaAge.beta1)^30))

(Prob71minus70 <- Probability71year-Probability70year)
(Prob31minus30 <- Probability31year-Probability30year)

#probability of 31 minus 30 is almost twice as much as probability of 71 minus 70, which when looking at the slope
#of the probability function in the plot makes sense, as the slope gets steeper as age increases.




#1.(c)
lowplasmaAge.pred <- cbind(lowplasmaAge.pred,
                   xb = predict(LowPlasmaAge),
                   v = influence(LowPlasmaAge)$hat)
head(lowplasmaAge.pred)

(plot.v <- ggplot(lowplasmaAge.pred, aes(age, v)) + 
    geom_point() +
    geom_hline(yintercept = 2*length(LowPlasmaAge$coefficients)/nrow(plasma), 
               color = "red", size = 1) +
    #facet_wrap(~ highpm10) +
    labs(title = "Leverage vs age, by Y=0 or Y=1",
         caption = "2(p+1)/n in red") +
    theme(text = element_text(size = 14)))

LinearLowPlasmaAge <- lm(lowplasma ~ age, data = plasma)
summary(LinearLowPlasmaAge)


LinearLowPlasmaAge.pred <- cbind(plasma,
                           xb = predict(LinearLowPlasmaAge),
                           v = influence(LinearLowPlasmaAge)$hat)
head(LinearLowPlasmaAge.pred)

#In the same plot, but in a different colour, add the leverage values from a linear regression with age as covariate
plot.v +
  geom_point(data = LinearLowPlasmaAge.pred, size = 1, 
             color = "red") +
  geom_hline(yintercept = 2*length(LinearLowPlasmaAge$coefficients)/nrow(plasma), 
             color = "red", size = 1) +
  #facet_wrap(~ highpm10) +
  labs(title = "Leverage vs age, by Y=0 or Y=1",
       caption = "2(p+1)/n in red, red dots = linear leverage, black dots = logistic leverage") +
  theme(text = element_text(size = 14))
  
  
#Identify the observations with the highest leverage (there's more than one with the same
#value) and highlight them in the plot in 1.(b)
which(lowplasmaAge.pred$v >0.022)
LargeLeverages <- which(lowplasmaAge.pred$v >0.022)

plot.p +
  geom_point(data = lowplasmaAge.pred[LargeLeverages, ], size = 3, 
             color = "red", shape = 24) 




#1.(d)
lowplasmaAge.pred$devres <- influence(LowPlasmaAge)$dev.res
lowplasmaAge.pred$devstd <- lowplasmaAge.pred$devres/sqrt(1 - lowplasmaAge.pred$v)
head(lowplasmaAge.pred)


ggplot(lowplasmaAge.pred, aes(age, devstd, color = plasmacat)) +
  geom_point() +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = c(-2, 2), linetype = "dashed", size = 1) +
  geom_hline(yintercept = c(-3, 3), linetype = "dotted", size = 1) +
  geom_point(data = lowplasmaAge.pred[LargeLeverages, ], size = 3, 
             color = "red", shape = 24) +
  labs(title = "Standardized deviance residuals vs age",
       color = "Y", 
  caption = "y= +/- 3 and +/- 2") +
  theme(text = element_text(size = 14))

(LargestResidual <- which(abs(lowplasmaAge.pred$devstd) > 2))

plot.p +
  geom_point(data = lowplasmaAge.pred[LargestResidual, ], color = "green", shape = 7, size = 3)

#Explain why the residual is so large.
#maybe because it is the youngest person which also has high plasma, since no other young people have high plasma
#untill age ~31




#1.(e)
lowplasmaAge.pred$Dcook <- cooks.distance(LowPlasmaAge)
head(lowplasmaAge.pred)


ggplot(lowplasmaAge.pred, aes(age, Dcook, color = plasmacat)) +
  geom_point() +
  geom_hline(yintercept = 0) +
  #geom_hline(yintercept = c(-2, 2), linetype = "dashed", size = 1) +
  #geom_hline(yintercept = c(-3, 3), linetype = "dotted", size = 1) +
  geom_point(data = lowplasmaAge.pred[LargeLeverages, ], size = 3, 
             color = "red", shape = 24) +
  geom_point(data = lowplasmaAge.pred[LargestResidual, ], 
             color = "green", shape = 7, size = 3) +
  geom_hline(yintercept = 4/nrow(plasma), linetype = "dotted",
           size = 1) +
  labs(title = "Cook's distance vs age",
       color = "Y", 
       caption = "4/n in black, high leverage and residuals highlighted") +

  theme(text = element_text(size = 14))

#Which observation had the largest influence? The second largest? Explain why, with some help from the plot in 1.(b).
#observation with highest residual had largest influence which was the 19 year old.
#the second largest were the persons that were the age of 31, which is also a very young age to have 
#high plasma compared to many other participants.
which(lowplasmaAge.pred$Dcook > 0.02)



#PART 2 ####
#2.(a)
InterceptModel <- glm(lowplasma ~ 1, family = "binomial", data = plasma)
AllBackgroundModel <- glm(lowplasma ~ age + sex + smokstat + quetelet, family ="binomial", data = plasma)

# Forward selection####
# start with a model, e.g. model 0,
# specify the scope,
# upper = largest model allowed
# and a direction:
step(InterceptModel, 
     scope = list(upper = AllBackgroundModel), 
     direction = "forward")
#Report the order in which the variables were entered and how AIC changed at each step:
#order: quetelet, quetelet + smokstat, quetelet + smokstat + age
#AIC: emptyAIC: 358.99, queteletAIC: 347.79, (quetelet + smokstat)AIC: 336.92, (quetelet + smokstat + age)AIC: 330.69
#not adding sex gave smaller AIC hence it was never added.
BackgroundModel <- glm(lowplasma ~ quetelet + smokstat + age, family = "binomial", data = plasma)
(BackgroundModel.sum <- summary(BackgroundModel))

(BackgroundModelBetaEstimates <- BackgroundModel.sum$coefficients)
(ExpBackgroundModelBetaEstimates <- exp(BackgroundModel.sum$coefficients))

(BackgroundModelConfInt <- confint(BackgroundModel))
(ExpBackgroundModelConfInt <- exp(confint(BackgroundModel)))



plasma$agecat <- cut(plasma$age, breaks = c(0, 40, 55, 100))


BackgroundModel.pred <- cbind(
  plasma,
  phat = predict(BackgroundModel, type = "response"))


BackgroundModel.pred <- cbind(
  BackgroundModel.pred,
  logit = predict(BackgroundModel, se.fit = TRUE))
head(BackgroundModel.pred)
# An unnecessary variable:
BackgroundModel.pred$logit.residual.scale <- NULL

# Calculate confidence intervals for the log odds####
# standard normal quantile:
(lambda <- qnorm(1 - 0.05/2))
BackgroundModel.pred$logit.lwr <- BackgroundModel.pred$logit.fit - lambda*BackgroundModel.pred$logit.se.fit
BackgroundModel.pred$logit.upr <- BackgroundModel.pred$logit.fit + lambda*BackgroundModel.pred$logit.se.fit
head(BackgroundModel.pred)

# transform the log-odds intervals into C.I. for odds####
BackgroundModel.pred$odds.lwr <- exp(BackgroundModel.pred$logit.lwr)
BackgroundModel.pred$odds.upr <- exp(BackgroundModel.pred$logit.upr)
head(BackgroundModel.pred)

# transform the odds intervals into C.I. for p####
BackgroundModel.pred$p.lwr <- BackgroundModel.pred$odds.lwr/(1 + BackgroundModel.pred$odds.lwr)
BackgroundModel.pred$p.upr <- BackgroundModel.pred$odds.upr/(1 + BackgroundModel.pred$odds.upr)
head(BackgroundModel.pred)



#Plot lowplasma against age in black, add the predicted probabilites from the model as
#points with colour given by bmicat, and divide into subplots according to smokstat.
(plot.lowplasmaVSage <- ggplot(BackgroundModel.pred, aes(age, lowplasma)) +
    geom_point() +
    #geom_smooth(se = FALSE, linetype = "dashed") +
    geom_point(aes(y = phat, color = bmicat), size = 1) +
    #geom_ribbon(aes(ymin = p.lwr, ymax = p.upr), alpha = 0.2) +
    facet_wrap(~ smokstat) +
    xlab("age") +
    ylab("low plasma") +
    labs(title = "High plasma (=0) or low plasma (=1) vs age",
         caption = "coloured dots = probabilites") +
    theme(text = element_text(size = 14)))
  

#Also make a modified version with quetelet on the x-axis and colour given by agecat instead.
(plot.lowplasmaVSquetelet <- ggplot(BackgroundModel.pred, aes(quetelet, lowplasma)) +
  geom_point() +
  #geom_smooth(se = FALSE, linetype = "dashed") +
  geom_point(aes(y = phat, color = agecat), size = 1) +
  #geom_ribbon(aes(ymin = p.lwr, ymax = p.upr), alpha = 0.2) +
  facet_wrap(~ smokstat) +
  xlab("BMI") +
  ylab("low plasma") +
  labs(title = "High plasma (=0) or low plasma (=1) vs BMI",
       caption = "coloured dots = probabilites") +
  theme(text = element_text(size = 14)))




#2.(b)
#Leverage
BackgroundModel.pred <- cbind(BackgroundModel.pred,
                           xb = predict(BackgroundModel),
                           v = influence(BackgroundModel)$hat)
head(BackgroundModel.pred)

#standardised deviance residuals 
BackgroundModel.pred$devres <- influence(BackgroundModel)$dev.res
BackgroundModel.pred$devstd <- BackgroundModel.pred$devres/sqrt(1 - BackgroundModel.pred$v)
head(BackgroundModel.pred)

#Cooks D
BackgroundModel.pred$Dcook <- cooks.distance(BackgroundModel)
head(BackgroundModel.pred)

#Plot the leverage, with suitable reference line, against age, in colors by bmicat and facets by smokstat
ggplot(BackgroundModel.pred, aes(age, v, color = bmicat)) + 
  geom_point() +
  geom_hline(yintercept = 2*length(BackgroundModel$coefficients)/nrow(plasma), 
             color = "red", size = 1) +
  facet_wrap(~ smokstat) +
  labs(title = "Leverage vs age, by Y=0 or Y=1",
       caption = "2(p+1)/n in red") +
  theme(text = element_text(size = 14))


#Also plot it against quetelet in colors by agecat instead.
ggplot(BackgroundModel.pred, aes(quetelet, v, color = agecat)) + 
  geom_point() +
  geom_hline(yintercept = 2*length(BackgroundModel$coefficients)/nrow(plasma), 
             color = "red", size = 1) +
  facet_wrap(~ smokstat) +
  labs(title = "Leverage vs BMI, by Y=0 or Y=1",
       caption = "2(p+1)/n in red") +
  theme(text = element_text(size = 14))

#What kind of combination of age, quetelet and smoking gives the largest leverage values?
#current smokers with older age (highest leverage was underweight current smoker of age 70+)
#current smokers with low bmi (highest leverage was current smoker age 55+ with very low BMI)


#Plot the standardised deviance residuals, with suitable reference lines, in the same two ways
#as the leverage and identify all observations where the residual is larger than +/- 2.
ggplot(BackgroundModel.pred, aes(age, devstd, color = bmicat)) +
  geom_point() +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = c(-2, 2), linetype = "dashed", size = 1) +
  facet_wrap(~ smokstat) +
  labs(title = "Standardized deviance residuals vs age, by Y=0 or Y=1",
       caption = "2(p+1)/n in red") +
  theme(text = element_text(size = 14))


ggplot(BackgroundModel.pred, aes(quetelet, devstd, color = agecat)) +
  geom_point() +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = c(-2, 2), linetype = "dashed", size = 1) +
  facet_wrap(~ smokstat) +
  labs(title = "Standardized deviance residuals vs BMI, by Y=0 or Y=1",
       caption = "2(p+1)/n in red") +
  theme(text = element_text(size = 14))

LargestResiduals <- which(abs(BackgroundModel.pred$devstd) > 2)


#Plot Cook's distance in the same two ways as well, with suitable reference line(s) and highlight
#the observations with the large residuals.
ggplot(BackgroundModel.pred, aes(age, Dcook, color = bmicat)) +
  geom_point() +
  geom_hline(yintercept = 0) +
  #geom_hline(yintercept = c(-2, 2), linetype = "dashed", size = 1) +
  #geom_hline(yintercept = c(-3, 3), linetype = "dotted", size = 1) +
  geom_point(data = BackgroundModel.pred[LargestResiduals, ], 
             color = "red", shape = 24, size = 3) +
  geom_hline(yintercept = 4/nrow(plasma), linetype = "dotted",
             size = 1) +
  labs(title = "Cook's distance vs age",
       color = "Y", 
       caption = "4/n in black, high residuals highlighted") +
  
  theme(text = element_text(size = 14))

ggplot(BackgroundModel.pred, aes(quetelet, Dcook, color = agecat)) +
  geom_point() +
  geom_hline(yintercept = 0) +
  #geom_hline(yintercept = c(-2, 2), linetype = "dashed", size = 1) +
  #geom_hline(yintercept = c(-3, 3), linetype = "dotted", size = 1) +
  geom_point(data = BackgroundModel.pred[LargestResiduals, ], 
             color = "red", shape = 24, size = 3) +
  geom_hline(yintercept = 4/nrow(plasma), linetype = "dotted",
             size = 1) +
  labs(title = "Cook's distance vs BMI",
       color = "Y", 
       caption = "4/n in black, high residuals highlighted") +
  
  theme(text = element_text(size = 14))



#Highlight the lowplasma-points for the observations with the large residuals in the two plots
#in 2.(a). Can you see a pattern here?
plot.lowplasmaVSage +
  geom_point(data = BackgroundModel.pred[LargestResiduals, ], 
             color = "red", shape = 24, size = 3)
  
plot.lowplasmaVSquetelet +
  geom_point(data = BackgroundModel.pred[LargestResiduals, ], 
             color = "red", shape = 24, size = 3)
#the largest residuals were all participants with high plasma, can't see any other pattern at this moment.
#either high BMI or current smoker.
#Discuss whether it would be a good idea to remove these observations from the data and refit the model without them.
#no, cheating with data



#2.(c)
AllDietarydModel <- glm(lowplasma ~ vituse + calories + fat + fiber + alcohol + cholesterol + betadiet
                        , family ="binomial", data = plasma)
#Backward AIC
step(AllDietarydModel)

DietModel <- glm(lowplasma ~ vituse + calories + fiber + betadiet, 
                 family = "binomial", data = plasma)

(DietModel.sum <- summary(DietModel))
(ExpDietModelBeta <- exp(DietModel.sum$coefficients))
(ExpDietModelConfInt <- exp(confint(DietModel)))


bic <- BIC(LowPlasmaAge, BackgroundModel, DietModel)
aic <- AIC(LowPlasmaAge, BackgroundModel, DietModel)
(collect.AIC <- data.frame(aic, bic))
# pseudo R2####
# Null model: ln L(b0)
InterceptModel <- glm(lowplasma ~ 1, family = "binomial", data = plasma)
(lnL0 <- logLik(InterceptModel)[1])

(R2CS.max <- 1 - (exp(lnL0))^(2/nrow(plasma)))
# Collect the log likelihoods L(betahat)
collect.AIC$loglik <- 
  c(logLik(LowPlasmaAge)[1],
    logLik(BackgroundModel)[1],
    logLik(DietModel)[1])
# calculate R2_McF;
collect.AIC$R2McF <- 1 - collect.AIC$loglik/lnL0
# calculate R2_McF,adj. Note that p+1 = df (and df.1):
collect.AIC$R2McF.adj <- 1 - (collect.AIC$loglik - (collect.AIC$df - 1))/lnL0
# calculate R2_CS:
collect.AIC$R2CS <- 1 - (exp(lnL0 - collect.AIC$loglik))^(2/nrow(plasma))
# Calculate R2_N:
collect.AIC$R2N <- collect.AIC$R2CS/R2CS.max

# Show them as % with one decimal value:
round(100*collect.AIC[, c("R2McF", "R2McF.adj", "R2CS", "R2N")], digits = 1)

# calculate the McFadden pseudo R^2, both unadjusted, R^2_McF, and adjusted, R^2_McF,adj, 
#and present them in a table together with the number of covariates, p, for each model
(collect.AIC)
#                 LowPlasmaAge    BackgroundModel    DietModel
# covariates p:        1                 4              5
#   R^2_McF   :   0.02877818        0.10169953      0.13545967
# R^2_McF,adj :   0.02317580        0.07929002      0.10744778

#Is it better to use only background variables or only dietary variables?
#only diet has largest R^2_McF,adj so it's best



#2.(d)
DietaryBackgroundModel <- glm (lowplasma ~ vituse + calories + fat + fiber + alcohol + cholesterol + betadiet
                               + age + sex + smokstat + quetelet , family ="binomial", data = plasma)

step(DietModel, 
     scope = list(lower = InterceptModel, upper = DietaryBackgroundModel),
     direction = "both")#, k = log(nrow(newdata)))
stepAIC <- glm(lowplasma ~ vituse + calories + fiber + betadiet + 
                 quetelet + age + smokstat, family = "binomial", data = plasma)

step(DietModel, 
     scope = list(lower = InterceptModel, upper = DietaryBackgroundModel),
     direction = "both", k = log(nrow(plasma)))
stepBIC <- glm(lowplasma ~ vituse + betadiet + quetelet + age, 
               family = "binomial", data = plasma)

summary(LowPlasmaAge) #AIC: 350.72
summary(DietModel) #AIC: 320.63
summary(BackgroundModel) #AIC: 330.69
summary(stepAIC) #AIC: 307.03
summary(stepBIC) #AIC: 309.13

(stepAIC.sum <- summary(stepAIC))
(ExpstepAICBeta <- exp(stepAIC.sum$coefficients))
(ExpstepAICConfInt <- exp(confint(stepAIC)))


AllBIC <- BIC(LowPlasmaAge, BackgroundModel, DietModel, stepAIC, stepBIC)
AllAIC <- AIC(LowPlasmaAge, BackgroundModel, DietModel, stepAIC, stepBIC)
(collect.allAIC <- data.frame(AllAIC, AllBIC))
collect.allAIC$loglik <- 
  c(logLik(LowPlasmaAge)[1],
    logLik(BackgroundModel)[1],
    logLik(DietModel)[1],
    logLik(stepAIC)[1],
    logLik(stepBIC)[1])
collect.allAIC$R2McF <- 1 - collect.allAIC$loglik/lnL0
# calculate R2_McF,adj. Note that p+1 = df (and df.1):
collect.allAIC$R2McF.adj <- 1 - (collect.allAIC$loglik - (collect.allAIC$df - 1))/lnL0
# calculate R2_CS:
collect.allAIC$R2CS <- 1 - (exp(lnL0 - collect.allAIC$loglik))^(2/nrow(plasma))
# Calculate R2_N:
collect.allAIC$R2N <- collect.allAIC$R2CS/R2CS.max


(collect.allAIC) #stepAIC smallest AIC and largest R2McF.adj

# 3 ####

#3.(a)
#Refitting the Age, Background, Diet and Final models:
AgeModel <- glm(lowplasma ~ age, family = "binomial", data = plasma)
BackgroundModel <- glm(lowplasma ~ quetelet + smokstat + age, family = "binomial", data = plasma)
DietModel <- glm(lowplasma ~ vituse + calories + fiber + betadiet, 
                 family = "binomial", data = plasma)
FinalModel <- glm(lowplasma ~ vituse + calories + fiber + betadiet + 
                 quetelet + age + smokstat, family = "binomial", data = plasma)

# estimate p_i using all the different models:

pred.phat <- cbind(
  plasma,
  p.Age = predict(AgeModel, type = "response"),
  p.Background = predict(BackgroundModel, type = "response"),
  p.Diet = predict(DietModel, type = "response"),
  p.Final = predict(FinalModel, type = "response"))
head(pred.phat)

# Confusion matrix for model 3 and model oslo####
# Calculate Y-hat using model 3 and model oslo.

pred.phat$yhat.Age <- as.numeric(pred.phat$p.Age > 0.5)
pred.phat$yhat.Background <- as.numeric(pred.phat$p.Background > 0.5)
pred.phat$yhat.Diet <- as.numeric(pred.phat$p.Diet > 0.5)
pred.phat$yhat.Final <- as.numeric(pred.phat$p.Final > 0.5)


(row.01 <- table(plasma$lowplasma))

(col.01.Age <- table(pred.phat$yhat.Age))
#doesnt work since it becomes a row table since there are no wrong predictions
#(confusion.Age <- table(pred.phat$lowplasma, pred.phat$yhat.Age))
confusion.Age <-matrix(c(0,0,80,235),ncol=2)
colnames(confusion.Age) <- c("0", "1")
rownames(confusion.Age) <- c("0", "1")
(confusion.Age <- as.table(confusion.Age))
(spec.Age <- confusion.Age[1, 1] / row.01[1])
(sens.Age <- confusion.Age[2, 2] / row.01[2])
(accu.Age <- sum(diag(confusion.Age)) / sum(confusion.Age))
col.01.Age[2] <- 315
(prec.Age <- confusion.Age[2, 2] / col.01.Age[2])

(col.01.Background <- table(pred.phat$yhat.Background))
(confusion.Background <- table(pred.phat$lowplasma, pred.phat$yhat.Background))
(spec.Background <- confusion.Background[1, 1] / row.01[1])
(sens.Background <- confusion.Background[2, 2] / row.01[2])
(accu.Background <- sum(diag(confusion.Background)) / sum(confusion.Background))
(prec.Background <- confusion.Background[2, 2] / col.01.Background[2])

(col.01.Diet <- table(pred.phat$yhat.Diet))
(confusion.Diet <- table(pred.phat$lowplasma, pred.phat$yhat.Diet))
(spec.Diet <- confusion.Diet[1, 1] / row.01[1])
(sens.Diet <- confusion.Diet[2, 2] / row.01[2])
(accu.Diet <- sum(diag(confusion.Diet)) / sum(confusion.Diet))
(prec.Diet <- confusion.Diet[2, 2] / col.01.Diet[2])

(col.01.Final <- table(pred.phat$yhat.Final))
(confusion.Final <- table(pred.phat$lowplasma, pred.phat$yhat.Final))
(spec.Final <- confusion.Final[1, 1] / row.01[1])
(sens.Final <- confusion.Final[2, 2] / row.01[2])
(accu.Final <- sum(diag(confusion.Final)) / sum(confusion.Final))
(prec.Final <- confusion.Final[2, 2] / col.01.Final[2])





#3.(b)
roc.Age <- roc(lowplasma ~ p.Age, data = pred.phat)
roc.df.Age <- coords(roc.Age, transpose = FALSE)
roc.df.Age$model <- "Age"
roc.Background <- roc(lowplasma ~ p.Background, data = pred.phat)
roc.df.Background <- coords(roc.Background, transpose = FALSE)
roc.df.Background$model <- "Background"
roc.Diet <- roc(lowplasma ~ p.Diet, data = pred.phat)
roc.df.Diet <- coords(roc.Diet, transpose = FALSE)
roc.df.Diet$model <- "Diet"
roc.Final <- roc(lowplasma ~ p.Final, data = pred.phat)
roc.df.Final <- coords(roc.Final, transpose = FALSE)
roc.df.Final$model <- "Final"

roc.df <- rbind(roc.df.Age, roc.df.Background, roc.df.Diet, roc.df.Final)

# Plot all the curves, in different colors:
ggplot(roc.df, aes(specificity, sensitivity,
                   color = model)) +
  geom_path(size = 1) +
  coord_fixed() +       # square plotting area
  scale_x_reverse() +   # Reverse scale on the x-axis!
  labs(title = "ROC-curves for all the models") +
  theme(text = element_text(size = 14))



# AUC####
roc.Age
auc(roc.Age)
# Confidence interval for AUC
(ci.Age <- ci(roc.Age))
(ci.Background <- ci(roc.Background))
(ci.Diet  <- ci(roc.Diet))
(ci.Final <- ci(roc.Final))
AllAUC <- matrix(c(ci.Age[1], ci.Background[1], ci.Diet[1], ci.Final[1],
                   ci.Age[3], ci.Background[3], ci.Diet[3], ci.Final[3],
                   ci.Age[2], ci.Background[2], ci.Diet[2], ci.Final[2]), ncol=3)
colnames(AllAUC) <- c("lower", "upper", "AUC")
rownames(AllAUC) <- c("Age", "Background", "Diet", "Final")
(AllAUC)


#Comparing AUC:
roc.test(roc.Age, roc.Final) #roc.Final better
roc.test(roc.Background, roc.Final) #roc.Final better
roc.test(roc.Diet, roc.Final) #roc.Final better

roc.test(roc.Age, roc.Background) #roc.Background better
roc.test(roc.Age, roc.Diet) #roc.Diet better

roc.test(roc.Background, roc.Diet) #not significant, i.e. can use any of the two models, they are equally good





#3.(c)
cutoff.Age.p <- 0.57
roc.df.Age[roc.df.Age$sensitivity > cutoff.Age.p & 
           roc.df.Age$specificity > cutoff.Age.p, ]
#Age cutoff p_i_hat : 0.57 (data number 33)
cutoff.Background.p <- 0.655
roc.df.Background[roc.df.Background$sensitivity > cutoff.Background.p & 
             roc.df.Background$specificity > cutoff.Background.p, ]
#Background cutoff p_i_hat: 0.655 (data number 136)
cutoff.Diet.p <- 0.6874
roc.df.Diet[roc.df.Diet$sensitivity > cutoff.Diet.p & 
             roc.df.Diet$specificity > cutoff.Diet.p, ]
#Diet cutoff p_i_hat: 0.6875 (data number 128)
cutoff.Final.p <- 0.69
roc.df.Final[roc.df.Final$sensitivity > cutoff.Final.p & 
              roc.df.Final$specificity > cutoff.Final.p, ]
#Final cutoff p_i_hat: 0.69 (data number 128)


#New confusion matrices, sensitivty, etc...
pred.phat$yhat.new.Age <- as.numeric(pred.phat$p.Age > 0.57)
pred.phat$yhat.new.Background <- as.numeric(pred.phat$p.Background > 0.655)
pred.phat$yhat.new.Diet <- as.numeric(pred.phat$p.Diet > 0.6874)
pred.phat$yhat.new.Final <- as.numeric(pred.phat$p.Final > 0.69)


(row.01 <- table(plasma$lowplasma))

(col.01.new.Age <- table(pred.phat$yhat.new.Age))
(confusion.new.Age <- table(pred.phat$lowplasma, pred.phat$yhat.new.Age))
(spec.new.Age <- confusion.new.Age[1, 1] / row.01[1])
(sens.new.Age <- confusion.new.Age[2, 2] / row.01[2])
(accu.new.Age <- sum(diag(confusion.new.Age)) / sum(confusion.new.Age))
(prec.new.Age <- confusion.new.Age[2, 2] / col.01.new.Age[2])

(col.01.new.Background <- table(pred.phat$yhat.new.Background))
(confusion.new.Background <- table(pred.phat$lowplasma, pred.phat$yhat.new.Background))
(spec.new.Background <- confusion.new.Background[1, 1] / row.01[1])
(sens.new.Background <- confusion.new.Background[2, 2] / row.01[2])
(accu.new.Background <- sum(diag(confusion.new.Background)) / sum(confusion.new.Background))
(prec.new.Background <- confusion.new.Background[2, 2] / col.01.new.Background[2])

(col.01.new.Diet <- table(pred.phat$yhat.Diet))
(confusion.new.Diet <- table(pred.phat$lowplasma, pred.phat$yhat.Diet))
(spec.new.Diet <- confusion.Diet[1, 1] / row.01[1])
(sens.new.Diet <- confusion.Diet[2, 2] / row.01[2])
(accu.new.Diet <- sum(diag(confusion.Diet)) / sum(confusion.Diet))
(prec.new.Diet <- confusion.Diet[2, 2] / col.01.Diet[2])

(col.01.new.Final <- table(pred.phat$yhat.new.Final))
(confusion.new.Final <- table(pred.phat$lowplasma, pred.phat$yhat.new.Final))
(spec.new.Final <- confusion.new.Final[1, 1] / row.01[1])
(sens.new.Final <- confusion.new.Final[2, 2] / row.01[2])
(accu.new.Final <- sum(diag(confusion.new.Final)) / sum(confusion.new.Final))
(prec.new.Final <- confusion.new.Final[2, 2] / col.01.new.Final[2])



#Comparing new sensitivity, specificity, etc. with new cutoff values
OldSpecSensAccuPrec <- matrix(c(spec.Age, spec.Background, spec.Diet, spec.Final,
                                sens.Age, sens.Background, sens.Diet, sens.Final,
                                accu.Age, accu.Background, accu.Diet, accu.Final,
                                prec.Age, prec.Background, prec.Diet, prec.Final), ncol=4)

colnames(OldSpecSensAccuPrec) <- c("Specificity", "Sensitivity", "Accuracy", "Precision")
rownames(OldSpecSensAccuPrec) <- c("Age", "Background", "Diet", "Final")
(OldSpecSensAccuPrec)

NewSpecSensAccuPrec <- matrix(c(spec.new.Age, spec.new.Background, spec.new.Diet, spec.new.Final,
                             sens.new.Age, sens.new.Background, sens.new.Diet, sens.new.Final,
                             accu.new.Age, accu.new.Background, accu.new.Diet, accu.new.Final,
                             prec.new.Age, prec.new.Background, prec.new.Diet, prec.new.Final), ncol=4)

colnames(NewSpecSensAccuPrec) <- c("Specificity", "Sensitivity", "Accuracy", "Precision")
rownames(NewSpecSensAccuPrec) <- c("Age", "Background", "Diet", "Final")
(NewSpecSensAccuPrec)



#3.(d)
pred.sort <- pred.phat[order(pred.phat$p.Age), ]
pred.sort$rank <- seq(1, nrow(pred.sort))
head(pred.sort)
# HL using hoslem.test####
# p+1:
length(AgeModel$coefficients)

# so we need g > 2
# while the smallest expected value is at least approx 5:
#g=3, g=4, g=5, g=6, g=7 and g=8 all had expected number of successes and failures larger than 5.
#for plotting i choose g=6
(HL.Age <- hoslem.test(pred.sort$lowplasma, pred.sort$p.Age, g = 6))
HL.Age$expected

# Collect the data in a useful form for plotting:
(HL.df.Age <- data.frame(group = seq(1, 6),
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

# Do the same for Background model:
length(BackgroundModel$coefficients)
#g=p+2=6 and larger g all give too small expected number of successes and failures,
(HL.Background <- hoslem.test(pred.sort$lowplasma, pred.sort$p.Background, 
                        g = 6))
HL.Background$expected

(HL.df.Background <- data.frame(group = seq(1, 6),
                          Obs0 = HL.Background$observed[, 1],
                          Obs1 = HL.Background$observed[, 2],
                          Exp0 = HL.Background$expected[, 1],
                          Exp1 = HL.Background$expected[, 2]))
# How many observations in each group?
HL.df.Background$Obs0 + HL.df.Background$Obs1

ggplot(HL.df.Background, aes(group)) +
  geom_line(aes(y = Obs0, linetype = "observed", color = "Y = 0"), size = 1) +
  geom_line(aes(y = Obs1, linetype = "observed", color = "Y = 1"), size = 1) +
  geom_line(aes(y = Exp0, linetype = "expected", color = "Y = 0"), size = 1) +
  geom_line(aes(y = Exp1, linetype = "expected", color = "Y = 1"), size = 1) +
  labs(title = "Background model: Observed and expected in each group",
       y = "number of observations") +
  scale_x_continuous(breaks = seq(1, 10)) +
  theme(text = element_text(size = 14))

# and for Diet model:
length(DietModel$coefficients) 
#g=p+2=7 and larger g all give too small expected number of successes and failures,
(HL.Diet <- hoslem.test(pred.sort$lowplasma, pred.sort$p.Diet, 
                     g = 7))
HL.Diet$expected
(HL.df.Diet <- data.frame(group = seq(1, 7),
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



# and for Final model:
length(FinalModel$coefficients) 
#g=p+2=11 and larger g all give too small expected number of successes and failures,
(HL.Final <- hoslem.test(pred.sort$lowplasma, pred.sort$p.Final, 
                        g = 11))
HL.Final$expected
(HL.df.Final <- data.frame(group = seq(1, 11),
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





