library(ggplot2)
#  install.packages('plyr')
library(plyr)
library(dplyr)
plasma.data <- read.delim("data/plasma.txt")
head(plasma.data)
summary(plasma.data)



# 1.a ####
# remove zero values
plasma.data <- plasma.data[plasma.data$betaplasma > 0, ][
                c("betaplasma", "age","smokstat", "bmicat", "sex", "quetelet")]
# This will cause a problem with one observation. Which one and why? log(0) is hard

ggplot(plasma.data) + geom_point(aes(age, betaplasma), size = 3)  +
  xlab("Age") +
  ylab("Betaplasma level") +
  labs(title = "Betaplasma level for different ages, linear") +
  theme(text = element_text(size = 18))


# Linear model analysis ####
plasma.modelagelin <- lm(betaplasma~age, data = plasma.data[c("age", "betaplasma")])
(plasma.modelagelin.summary <- summary(plasma.modelagelin))
(beta <- unname(plasma.modelagelin$coefficients))
confint(plasma.modelagelin)
plasma.modelagelin.summary$coefficients
plasma.modelagelin.pred <- cbind(plasma.data,
                 fit = predict(plasma.modelagelin),
                 conf = predict(plasma.modelagelin, interval = "confidence"),
                 pred = predict(plasma.modelagelin, interval = "prediction"))

(
  plot.data <- 
    ggplot(data = plasma.modelagelin.pred, aes(x = age, y = betaplasma)) + 
    geom_point(size = 3) +
    xlab("Age") +
    ylab("Betaplasma level") +
    labs(title = "Linear model for betaplasma level compared to age") +
    theme(text = element_text(size = 18)) +
    geom_line(aes(y = fit), color = "red", size = 1)+
    geom_ribbon(aes(ymin = conf.lwr, ymax = conf.upr), alpha = 0.2)+
    geom_line(aes(y = pred.lwr),
              color = "red", linetype = "dashed", size = 1) +
    geom_line(aes(y = pred.upr),
              color = "red", linetype = "dashed", size = 1)
)

# Error analysis
head(plasma.modelagelin.pred$e <- plasma.modelagelin$residuals)
(max.e <- max(abs(plasma.modelagelin.pred$e)))
(plasma.modelagelin.elims <- c(-max.e, max.e))

# Linear error vs yhat
ggplot(data = plasma.modelagelin.pred, 
       aes(x = betaplasma, y = e)) +
  geom_point(size = 3) +
  geom_smooth(method = "loess") +
  geom_hline(yintercept = 0) +
  expand_limits(y = plasma.modelagelin.elims) +
  xlab("yhat") +
  ylab("Residual") +
  labs(title = "Residuals vs predicted values, linear model") +
  theme(text = element_text(size = 18))

# linear Q-Q plot  
ggplot(data = plasma.modelagelin.pred, aes(sample = e)) +
  geom_qq(size = 3) +
  geom_qq_line() +
  labs(title = "Normal Q-Q-plot of the residuals, linear model") +
  theme(text = element_text(size = 18))

# Linear error hist plot
ggplot(data = plasma.modelagelin.pred, aes(x = e)) +
  geom_histogram(bins = 10) +
  xlab("Residuals") +
  labs(title = "Histogram of residuals, linear model") +
  theme(text = element_text(size = 18))

# vDont look good, the residuals are not close to normal distributed and the QQ-plot looks off

# Log model analysis ####
plasma.data$logBP  <- log(plasma.data$betaplasma)

ggplot(plasma.data) + geom_point(aes(age, logBP), size = 3)  +
  xlab("Age") +
  ylab("log(Betaplasma level)") +
  labs(title = "Betaplasma level for different ages, logarithmic") +
  theme(text = element_text(size = 18))

plasma.modelagelog <- lm(logBP~age, data = plasma.data[c("age", "logBP")])
(plasma.modelagelog.logsummary <- summary(plasma.modelagelog))
(lbeta <- unname(plasma.modelagelog$coefficients))
confint(plasma.modelagelog)
plasma.modelagelog.logsummary$coefficients
plasma.modelagelog.lpred <- cbind(plasma.data,
                  fit = predict(plasma.modelagelog),
                  conf = predict(plasma.modelagelog, interval = "confidence"),
                  pred = predict(plasma.modelagelog, interval = "prediction"))

(
  plot.data <- 
    ggplot(data = plasma.modelagelog.lpred, aes(x = age, y = logBP)) + 
    geom_point(size = 3) +
    xlab("Age") +
    ylab("log(Betaplasma level)") +
    labs(title = "Logarithmic model for betaplasma level compared to age") +
    theme(text = element_text(size = 18)) +
    geom_line(aes(y = fit), color = "red", size = 1)+
    geom_ribbon(aes(ymin = conf.lwr, ymax = conf.upr), alpha = 0.2)+
    geom_line(aes(y = pred.lwr),
              color = "red", linetype = "dashed", size = 1) +
    geom_line(aes(y = pred.upr),
              color = "red", linetype = "dashed", size = 1)
)

head(plasma.modelagelog.lpred$e <- plasma.modelagelog$residuals)
(lmax.e <- max(abs(plasma.modelagelog.lpred$e)))
(plasma.modelagelog.elims <- c(-lmax.e, lmax.e))

ggplot(data = plasma.modelagelog.lpred, 
       aes(x = betaplasma, y = e)) +
  geom_point(size = 3) +
  geom_smooth() +
  geom_hline(yintercept = 0) +
  expand_limits(y = plasma.modelagelog.elims) +
  xlab("Yhat") +
  ylab("Residual") +
  labs(title = "Residuals vs predicted values, logarithmic model") +
  theme(text = element_text(size = 18))

ggplot(data = plasma.modelagelog.lpred, aes(sample = e)) +
  geom_qq(size = 3) +
  geom_qq_line() +
  labs(title = "Normal Q-Q-plot of the residuals, logarithmic model") +
  theme(text = element_text(size = 18))

ggplot(data = plasma.modelagelog.lpred, aes(x = e)) +
  geom_histogram(bins = 10) +
  xlab("Residuals") +
  labs(title = "Histogram of residuals, logarithmic model") +
  theme(text = element_text(size = 18))

# Residuals looks almost normal distributed, all residual plots looks good!

# 1.b ####

plasma.modelagelog.lpred$exp.fit <- exp(plasma.modelagelog.lpred$fit)
plasma.modelagelog.lpred$expconf.lwr <- exp(plasma.modelagelog.lpred$conf.lwr)
plasma.modelagelog.lpred$expconf.upr <- exp(plasma.modelagelog.lpred$conf.upr)
plasma.modelagelog.lpred$exppred.lwr <- exp(plasma.modelagelog.lpred$pred.lwr)
plasma.modelagelog.lpred$exppred.upr <- exp(plasma.modelagelog.lpred$pred.upr)
plasma.modelagelog.lpred

# Plot plasma beta-carotene against age together with the estimated relationship, a confidence
# interval for the fitted line and a prediction interval for new observations.
(
  plot.data <- 
    ggplot(data = plasma.modelagelog.lpred, aes(x = age, y = betaplasma)) + 
    geom_point(size = 3) +
    xlab("Age") +
    ylab("Betaplasma ng/ml") +
    labs(title = "Model for betaplasma level related to age") +
    theme(text = element_text(size = 18)) +
    geom_line(aes(y = exp.fit), color = "red", size = 1)+
    geom_ribbon(aes(ymin = expconf.lwr, ymax = expconf.upr), alpha = 0.2)+
    geom_line(aes(y = exppred.lwr),
              color = "red", linetype = "dashed", size = 1) +
    geom_line(aes(y = exppred.upr),
              color = "red", linetype = "dashed", size = 1)
)

(a <- exp(plasma.modelagelog.logsummary$coefficients[1]))
(Ia <- exp(confint(plasma.modelagelog)[1, ]))


# Describe what happens, on average, to the plasma beta-carotene level if we increase the age
# by 1 year. Include a 95 % confidence interval for this change rate
(b <- exp(plasma.modelagelog.logsummary$coefficients[2]))
(Ib <- exp(confint(plasma.modelagelog)[2, ]))


# answer
b # Change rate for plasma beta-carotene
confint(plasma.modelagelog)[2, ] # Confidence intervall

# Does the size of the change (measured in ng/ml) depend on age? Explain why and illustrate
# The change seems to be dependent on age , otherwise the linear model would suffice
# (the interval does not include zero)



# by calculating the additive difference in expected plasma beta-carotene levels between a 30-
# year old person and a 31-year old, comparing with the difference between a 70-year old and
# a 71-year old. Relate the size of the differences to the yearly change.


(changeyear30 <- 
    exp(predict(plasma.modelagelog, newdata = data.frame(age = 31), 
                interval = "prediction"))-
    exp(predict(plasma.modelagelog, newdata = data.frame(age = 30), 
                interval = "prediction"))
  )

(changeyear70 <- 
    exp(predict(plasma.modelagelog, newdata = data.frame(age = 71), 
                interval = "prediction"))-
    exp(predict(plasma.modelagelog, newdata = data.frame(age = 70), 
                interval = "prediction"))
)

# Smaller change for 30-31 than 70-71

# 1.c ####
(pred30 <-exp(predict(plasma.modelagelog, newdata = data.frame(age = 30), 
                      interval = "prediction")))

(pred70 <- exp(predict(plasma.modelagelog, newdata = data.frame(age = 70),
                       interval = "prediction")))
# Interval
(pred30[3]-pred30[2])
(pred70[3]-pred70[2])

#Relative interval width
(pred30[3]-pred30[2])/pred30[1]

(pred70[3]-pred70[2])/pred70[1]

# Not any significant procentual difference in the intervalls.



# 2



# 2.a ####
head(plasma.data)
plasma.data$sex <- factor(plasma.data$sex,
                          levels = c(1, 2), 
                          c("Male", "Female")
                          )
plasma.data$smokstat <- factor(plasma.data$smokstat ,
                               levels = c(1, 2, 3), 
                               c("Never", "Former", "Current smoker")
                               )
plasma.data$bmicat <- factor(plasma.data$bmicat,
                               levels = c(1, 2, 3, 4), 
                             c("Underweight", "Normal", "Overweight", "Obese")
                             )

count(plasma.data, "sex") # Best refernce category: Female
count(plasma.data, "smokstat") # Best refernce category: Never
count(plasma.data, "bmicat") # Best refernce category: Normal



# 2.b ####
plasma.data <- plasma.data[plasma.data$betaplasma > 0, ][
                c("betaplasma", "age", "smokstat", "bmicat", "sex", "quetelet")]
plasma.data$logBP <- log(plasma.data$betaplasma)
plasma.data$bmicat <- relevel(plasma.data$bmicat, "Underweight")
plasma.modelB1 <- lm(logBP~age + bmicat, data = plasma.data[c("logBP","age", 
                                                              "bmicat" )])
summary(plasma.modelB1)

ggplot(data = plasma.data, aes(x = age, y = logBP)) +
  geom_point()+
  facet_wrap(~ bmicat)


plasma.data$bmicat <- relevel(plasma.data$bmicat, "Normal")
plasma.modelB2 <- lm(logBP~age + bmicat, data = plasma.data[c("bmicat", 
                                                              "logBP", "age")])
summary(plasma.modelB2)

# WHy is B2 model better?    The Normal category has much more data points.

# 2.c ####
plasma.model2cbmicat <- lm(logBP~age + bmicat + sex + smokstat, data =
                       plasma.data[c("bmicat", "logBP", "age", "sex", "smokstat")])
(plasma.model2cbmicat.sum <- summary(plasma.model2cbmicat))
plasma.model2cbmicat$coefficients
exp(plasma.model2cbmicat$coefficients)
confint(plasma.model2cbmicat)


# tests

# H0: beta1 = 0
# Is this model significantly better than a model with only an intercept?
summary(plasma.model2cbmicat)
# Yes its much better, Pr is small, F is big --> H0 can be thrown out


#Is this model significantly better than the model in Part 1, using only age?
anova(plasma.modelagelog, plasma.model2cbmicat)
# Yes its much better, Pr is small, F is big --> H0 can be thrown out


#For each of the variables (age, sex, smokstat and bmicat), is a model with that
#variable significantly better than a model without that variable, keeping all the other
#variables?
plasma.model2Cnoage <- lm(logBP~bmicat + sex + smokstat, data =
                           plasma.data[c("bmicat", "logBP", "sex", "smokstat")])
anova(plasma.model2Cnoage, plasma.model2cbmicat)
# H0 can be thrown out --> plasma.model2cbmicat is better than the no age model

plasma.model2Cnosex <- lm(logBP~bmicat + age + smokstat, data =
                            plasma.data[c("bmicat", "logBP", "age", "smokstat")])
anova(plasma.model2Cnosex, plasma.model2cbmicat)
# H0 can be thrown out --> plasma.model2cbmicat is better than the no sex model
# Sot super significant though

plasma.model2Cnobmicat <- lm(logBP~sex + age + smokstat, data =
                            plasma.data[c("age", "logBP", "sex", "smokstat")])
anova(plasma.model2Cnobmicat, plasma.model2cbmicat)
# H0 can be thrown out --> plasma.model2cbmicat is better than the no bmicat model

plasma.model2Cnosmokstat <- lm(logBP~bmicat + sex + age, data =
                            plasma.data[c("bmicat", "logBP", "sex", "age")])
anova(plasma.model2Cnosmokstat, plasma.model2cbmicat)
# H0 can be thrown out --> plasma.model2cbmicat is better than the no smokstat model

# All models are better than the vanilla it seams, the bmicat variable makes the bigest
# significant improvement


# Is the "Underweight" BMI category significantly different from the reference category,
# given all the other variables?
exp(plasma.model2cbmicat$coefficients)
# the "Underweight" BMI category makes the betaplasma go up, the only other variable that does this 
# is age, but it does not have a huge difference from the reference category "normal"
count(plasma.data, "bmicat")
# the "Underweight" BMI category have 40 times less data points, which is a huge diff



# 2.d ####
plasma.model2cbmicat.lpred <- cbind(plasma.data,
                  fit = predict(plasma.model2cbmicat),
                  conf = predict(plasma.model2cbmicat, interval = "confidence"),
                  pred = predict(plasma.model2cbmicat, interval = "prediction")
                  )
plasma.model2cbmicat.lpred$e <- plasma.model2cbmicat$residuals
lmax.e <- max(abs(plasma.model2cbmicat.lpred$e))
plasma.model2cbmicat.logelims <- c(-lmax.e, lmax.e)

plasma.model2cbmicat.lpred$exp.fit <- exp(plasma.model2cbmicat.lpred$fit)
plasma.model2cbmicat.lpred$expconf.lwr <- exp(plasma.model2cbmicat.lpred$conf.lwr)
plasma.model2cbmicat.lpred$expconf.upr <- exp(plasma.model2cbmicat.lpred$conf.upr)
plasma.model2cbmicat.lpred$exppred.lwr <- exp(plasma.model2cbmicat.lpred$pred.lwr)
plasma.model2cbmicat.lpred$exppred.upr <- exp(plasma.model2cbmicat.lpred$pred.upr)

(
  plot.data <- 
    ggplot(data = plasma.model2cbmicat.lpred, aes(x = age, y = betaplasma, 
                                                  color = sex)) + 
    facet_grid(smokstat ~ relevel(bmicat, "Underweight")) +
    geom_point() +
    theme(text = element_text(size = 18)) +
    geom_line(aes(y = exp.fit), color = "#FD31F4", size = 1)+
    geom_ribbon(aes(ymin = expconf.lwr, ymax = expconf.upr), alpha = 0.2)+
    geom_line(aes(y = exppred.lwr), linetype = "dashed", size = 1) +
    geom_line(aes(y = exppred.upr), linetype = "dashed", size = 1)
)


# Do we have any underweight men in the data? No
#  Any underweight former smokers of either sex? no



# Use the model to estimate the plasma beta-carotene level, with confidence and prediction
#intervals, for an underweight former smoking male of average age. Should we rely on this
#estimate?

(pred2d <-exp(predict(plasma.model2cbmicat, 
                      newdata = data.frame(age = 30, 
                                           bmicat = "Underweight",
                                           sex = "Male",
                                           smokstat = "Former"), 
                      interval = "prediction")))
# Should not rely on this estimate
# Not very much

# What happens to the (log) plasma beta-carotene levels when the BMI increases?
plasma.model2cbmicat$coefficients
# The higher the BMI the lower the beta-carotene levels in the plasma get


# 2.e ####
plasma.model2equetelet <- lm(logBP~age + quetelet + sex + smokstat, data =
                           plasma.data[c("quetelet", "logBP", "age", "sex", 
                                         "smokstat")])
summary(plasma.model2equetelet)
plasma.model2equetelet$coefficients
exp(plasma.model2equetelet$coefficients)
confint(plasma.model2equetelet)
confint(plasma.model2cbmicat)
# Did the parameters for the other variables change in any substantial way?
# Very small difference in betas except the intercept which has a big diff

exp(confint(plasma.model2equetelet))
exp(confint(plasma.model2cbmicat))
# Very small difference in betas except the intercept which has a big diff


(pred2en1m <-exp(predict(plasma.model2cbmicat, 
                      newdata = data.frame(age = 30, 
                                           bmicat = "Normal",
                                           sex = "Male",
                                           smokstat = "Former"), 
                      interval = "prediction")))
(pred2en1f <-exp(predict(plasma.model2cbmicat, 
                      newdata = data.frame(age = 30, 
                                           bmicat = "Normal",
                                           sex = "Female",
                                           smokstat = "Former"), 
                      interval = "prediction")))
# Explain why the confidence intervals for the man are wider than the corresponding intervals
# for the woman
# Its the opposite, the interval is larger for the woman, conf interval should be smaller for females
# due to there being way more data points for females

(pred2en2m <-exp(predict(plasma.model2equetelet, 
                      newdata = data.frame(age = 30, 
                                           quetelet = 20,
                                           sex = "Male",
                                           smokstat = "Former"), 
                      interval = "prediction")))
(pred2en2f <-exp(predict(plasma.model2equetelet, 
                      newdata = data.frame(age = 30, 
                                           quetelet = 20,
                                           sex = "Female",
                                           smokstat = "Former"), 
                      interval = "prediction")))

# The confidence interval for the males are smaller
# No male data points for BMI 20



# How would the expected plasma beta-carotene level change if we used a BMI of 32 (obese)
# instead of 20 (normal)?
(pred2eo1m <-exp(predict(plasma.model2cbmicat, 
                        newdata = data.frame(age = 30, 
                                             bmicat = "Obese",
                                             sex = "Male",
                                             smokstat = "Former"), 
                        interval = "prediction")))
(pred2eo1f <-exp(predict(plasma.model2cbmicat, 
                        newdata = data.frame(age = 30, 
                                             bmicat = "Obese",
                                             sex = "Female",
                                             smokstat = "Former"), 
                        interval = "prediction")))
(pred2eo2m <-exp(predict(plasma.model2equetelet, 
                        newdata = data.frame(age = 30, 
                                             quetelet = 32,
                                             sex = "Male",
                                             smokstat = "Former"), 
                        interval = "prediction")))
(pred2eo2f <-exp(predict(plasma.model2equetelet, 
                        newdata = data.frame(age = 30, 
                                             quetelet = 32,
                                             sex = "Female",
                                             smokstat = "Former"), 
                        interval = "prediction")))

# How would the expected plasma beta-carotene level change if we used a BMI of 32 (obese)
# instead of 20 (normal)? 
# It would go down, which it does in our predictions aswell
 
# For both models, express the relative difference as a function of the
# relevant b-parameters and estimate it, with confidence intervals.
plasma.model2equetelet$coefficients
plasma.model2cbmicat$coefficients
mode <- unname(plasma.model2equetelet$coefficients)[c(1,3)]
modc <- unname(plasma.model2cbmicat$coefficients)[c(1,5)]

(diffmodele = exp(mode[2]))
(diffmodelc = exp(modc[2]*32) - exp(modc[2]*20))

# 2.f ####
# Is quetelet significant in this extended model?
# Yes, quetelet is more significant than all the bmicat categories
#Is bmicat significant?
# Not really
# Explain why it is problematic to use both variables in the model.
# Its problematic because they describe the same thing 
plasma.model2ffull <- lm(logBP~age + quetelet + bmicat + sex + smokstat, data =
                               plasma.data[c("quetelet", "bmicat", "logBP", 
                                             "age", "sex", "smokstat")])
summary(plasma.model2ffull)
plasma.model2ffull$coefficients
exp(plasma.model2ffull$coefficients)
exp(confint(plasma.model2ffull))

# H0 model2cbmicat better than model2ffull
anova(plasma.model2cbmicat, plasma.model2ffull)
# Pr(>F) = 0.07683 --> Throw away H0

# H0 model2equetelet better than model2ffull
anova(plasma.model2equetelet, plasma.model2ffull)
# Pr(>F) = 0.85 --> H0 seems plausible

# We can see that the quetelet model seams like the best one
# 


# 3.a ####
sum.quetelet <- summary(plasma.model2equetelet)
sum.bmicat <- summary(plasma.model2cbmicat)

sum.quetelet$r.squared
sum.quetelet$adj.r.squared

sum.bmicat$r.squared
sum.bmicat$adj.r.squared

AIC(plasma.model2equetelet, plasma.model2cbmicat)
BIC(plasma.model2equetelet, plasma.model2cbmicat)

# R^2 and R-adj are higher for the quetelet and both AIC and BIC are lower for quetelet

background.model <- plasma.model2equetelet
age.model <- plasma.modelagelog



# 3.b ####
library(GGally)
plasma.data <- read.delim("data/plasma.txt")
plasma.data <- plasma.data[plasma.data$betaplasma > 0, ]
plasma.contx <- plasma.data[, c("age", "quetelet", "calories", "fat", 
                                "fiber", "alcohol", "cholesterol", "betadiet")]
plasma.cor <- cor(plasma.contx)
ggpairs(plasma.contx)

# cor > 0.7 : fat - cholesterol, fat - calories
ggplot(plasma.data, aes(x = fat, y = calories)) +
  labs(title = "Correlation = 0.871")+
  geom_point(size = 3)


ggplot(plasma.data, aes(x = fat, y = cholesterol)) +
  labs(title = "Correlation = 0.704")+
  geom_point(size = 3)


# The alcohol category has an enormous fat alcoholic in it.
# This correlates to an outlier in calories aswell
ggplot(plasma.data, aes(x = age , y = alcohol)) +
  geom_point(size = 3)

# Selecting a suitable category for vitamin use
plasma.data$vituse <- factor(plasma.data$vituse,
                          levels = c(1, 2, 3), 
                          c("Yes, fairly often", "Yes, not often", "no")
)
# Report a frequency table for the categorical variable vituse
count(plasma.data, 'vituse')

# Reference category will be 1, Yes, fairly often
plasma.data$vituse <- relevel(plasma.data$vituse, "Yes, fairly often")


# 3.c ####

# Creating the Diet model
plasma.data$logBP  <- log(plasma.data$betaplasma)
plasma.model3cdiet.data <- plasma.data[c("logBP","age", "vituse", "calories", 
                       "fat", "fiber", "alcohol", "cholesterol", "betadiet")]
plasma.model3cdiet <- lm(logBP~ age + vituse + calories + fat + fiber + 
                           alcohol + cholesterol + betadiet, 
                         data = plasma.model3cdiet.data)


# Make predictions with the new model
plasma.model3cdiet.pred <- cbind(
  plasma.model3cdiet.data, 
  fit = predict(plasma.model3cdiet),
  r = rstudent(plasma.model3cdiet),
  D = cooks.distance(plasma.model3cdiet))

# Creating the list of leverages = v_ii
plasma.model3cdiet.pred$v <- influence(plasma.model3cdiet)$hat


# Ploting the leverages
ggplot(cbind(plasma.model3cdiet.pred), aes(x = age, y = v)) +
  geom_jitter(width = 1) +
  geom_hline(yintercept = 1/nrow(plasma.model3cdiet.data)) +
  geom_hline(yintercept = 
        2*length(plasma.model3cdiet$coefficients)/nrow(plasma.model3cdiet.data), 
             color = "red") +
  labs(title = "Leverage vs bmicat") +
  labs(caption = "y = 1/n (black) and 2(p+1)/n (red)") +
  theme(text = element_text(size = 18))+
  expand_limits(y = 0)

plasma.data[62,]
plasma.data[plasma.data$cholesterol > 600, ]
(I.biglev <- which(plasma.model3cdiet.pred$v > .5))
# its the sup ut , fat alco guy

# Is the extreme person (drinking the equivalent of 1 liter of vodka a day!) extreme in any other
# variables as well? 
ggpairs(plasma.contx)
# lots of alcohol --> lots of calories

# Reflect on whether it would be a good idea to use the logarithm of the alcohol consumption
# instead. Why not?
# Its not a good idea since there are a lot of data points with zero alcohol consumption

# 3.d ####

ggplot(plasma.model3cdiet.pred, aes(x = fit, y = r)) +
  geom_point(size = 3) +
  geom_hline(yintercept = c(-2, 0, 2)) +
  geom_hline(yintercept = c(-3, 3), linetype = 2) +
  geom_smooth() +
  geom_point(data = plasma.model3cdiet.pred[62,], 
             color = "red", size = 4, shape = 24) +
  labs(title = "Dietmodel: residuals vs fitted values") +
  xlab("fitted values (log weight)") +
  ylab("studentized residuals") +
  theme(text = element_text(size = 18))

ggplot(plasma.model3cdiet.pred, aes(x = fit, y = sqrt(abs(r)))) +
  geom_point(size = 3) +
  geom_hline(yintercept = c(sqrt(qnorm(0.75)), sqrt(2))) +
  geom_hline(yintercept = sqrt(3), linetype = 2) +
  geom_smooth() +
  geom_point(data = plasma.model3cdiet.pred[62,], 
             color = "red", size = 4, shape = 24)
  xlab("Fitted values") +
  ylab("sqrt(|r*|)") +
  labs(title = "Dietmodel: studentized residuals vs fitted values") +
  labs(caption = "y = 0.82, sqrt(2), sqrt(3)") +
  theme(text = element_text(size = 18))
  
#  Comment on the results and identify any observations
# with an unusually large (±) residual for future reference

# The residual for the extreme alcohol consumer is not big
  
# identifying the big ones:
(I.bigres <- which(sqrt(abs(plasma.model3cdiet.pred$r)) > sqrt(3)))
plasma.data[I.bigres, ]
  
# 3.e ####
# Cook's D
plasma.model3cdiet.pred$D <- cooks.distance(plasma.model3cdiet)
head(plasma.model3cdiet.pred)  

(I.bigD <- which(plasma.model3cdiet.pred$D > 0.04))
plasma.data[I.bigD,]

# Plot against r*
(f1.Pb <- length(plasma.model3cdiet$coefficients))
(f2.Pb <- plasma.model3cdiet$df.residual)
(cook.limit.model3cdiet <- qf(0.5, f1.Pb, f2.Pb))
ggplot(plasma.model3cdiet.pred, aes(fit, D)) + 
  geom_point(size = 3) +
  #geom_hline(yintercept = cook.limit.model3cdiet, color = "red") +
  geom_hline(yintercept = 4/nrow(plasma.model3cdiet.pred), linetype = 2, 
             color = "red") +
  geom_point(data = plasma.model3cdiet.pred[I.biglev,], 
             color = "red", size = 4, shape = 25) +
  geom_point(data = plasma.model3cdiet.pred[I.bigres,], 
             color = "red", size = 4, shape = 24) +
  geom_point(data = plasma.model3cdiet.pred[I.bigD,], 
             color = "red", size = 4, shape = 23) +
  xlab("Fitted values") +
  ylab("D_i") +
  labs(title = "Plasma: Cook's D") +
  labs(caption = "4/n (dashed), F_0.5, p+1, n-(p+1) (solid)") +
  theme(text = element_text(size = 18))



summary(plasma.model3cdiet)
# DFBETAS
head(dfbetas(plasma.model3cdiet))
plasma.model3cdiet.pred$df0 <- dfbetas(plasma.model3cdiet)[, "(Intercept)"]
plasma.model3cdiet.pred$df1 <- dfbetas(plasma.model3cdiet)[, "age"]
plasma.model3cdiet.pred$df2 <- dfbetas(plasma.model3cdiet)[, "vituseYes, not often"]
plasma.model3cdiet.pred$df3 <- dfbetas(plasma.model3cdiet)[, "vituseno"]
plasma.model3cdiet.pred$df4 <- dfbetas(plasma.model3cdiet)[, "calories"]
plasma.model3cdiet.pred$df5 <- dfbetas(plasma.model3cdiet)[, "fat"]
plasma.model3cdiet.pred$df6 <- dfbetas(plasma.model3cdiet)[, "fiber"]
plasma.model3cdiet.pred$df7 <- dfbetas(plasma.model3cdiet)[, "alcohol"]
plasma.model3cdiet.pred$df8 <- dfbetas(plasma.model3cdiet)[, "cholesterol"]
plasma.model3cdiet.pred$df9 <- dfbetas(plasma.model3cdiet)[, "betadiet"]

#dfbetas for beta_1 vs age:
ggplot(plasma.model3cdiet.pred, aes(x = age, y = df1)) +
  geom_point(size = 2) +
  geom_point(data = plasma.model3cdiet.pred[I.biglev,], 
             color = "red", size = 4, shape = 25) +
  geom_point(data = plasma.model3cdiet.pred[I.bigres,], 
             color = "red", size = 4, shape = 24) +
  geom_point(data = plasma.model3cdiet.pred[I.bigD,], 
             color = "red", size = 4, shape = 23) +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = sqrt(cook.limit.model3cdiet)*c(-1, 1), color = "red") +
  geom_hline(yintercept = 2/sqrt(nrow(plasma.data))*c(-1, 1), color = "red", 
             linetype = "dashed") +
  ylab("DFBETAS_1(i)") +
  xlab("age") +
  labs(title = "Plasma: DFBETAS_1: impact on the intercept") +
  labs(caption = "y = sqrt(F_0.5) and 2/sqrt(n)") +
  theme(text = element_text(size = 18))

#dfbetas for beta_4 vs calories:
ggplot(plasma.model3cdiet.pred, aes(x = calories, y = df4)) +
  geom_point(size = 2) +
  geom_point(data = plasma.model3cdiet.pred[I.biglev,], 
             color = "red", size = 4, shape = 25) +
  geom_point(data = plasma.model3cdiet.pred[I.bigres,], 
             color = "red", size = 4, shape = 24) +
  geom_point(data = plasma.model3cdiet.pred[I.bigD,], 
             color = "red", size = 4, shape = 23) +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = sqrt(cook.limit.model3cdiet)*c(-1, 1), color = "red") +
  geom_hline(yintercept = 2/sqrt(nrow(plasma.data))*c(-1, 1), color = "red", 
             linetype = "dashed") +
  ylab("DFBETAS_4(i)") +
  xlab("Calories") +
  labs(title = "Plasma: DFBETAS_4 vs Calories") +
  labs(caption = "y = sqrt(F_0.5) and 2/sqrt(n)") +
  theme(text = element_text(size = 18))

#dfbetas for beta_5 vs fat:
ggplot(plasma.model3cdiet.pred, aes(x = fat , y = df5)) +
  geom_point(size = 2) +
  geom_point(data = plasma.model3cdiet.pred[I.biglev,], 
             color = "red", size = 4, shape = 25) +
  geom_point(data = plasma.model3cdiet.pred[I.bigres,], 
             color = "red", size = 4, shape = 24) +
  geom_point(data = plasma.model3cdiet.pred[I.bigD,], 
             color = "red", size = 4, shape = 23) +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = sqrt(cook.limit.model3cdiet)*c(-1, 1), color = "red") +
  geom_hline(yintercept = 2/sqrt(nrow(plasma.data))*c(-1, 1), color = "red", 
             linetype = "dashed") +
  ylab("DFBETAS_5(i)") +
  xlab("fat") +
  labs(title = "Plasma: DFBETAS_5 vs fat") +
  labs(caption = "y = sqrt(F_0.5) and 2/sqrt(n)") +
  theme(text = element_text(size = 18))

#dfbetas for beta_6 vs Fiber:
ggplot(plasma.model3cdiet.pred, aes(x = fiber , y = df6)) +
  geom_point(size = 2) +
  geom_point(data = plasma.model3cdiet.pred[I.biglev,], 
             color = "red", size = 4, shape = 25) +
  geom_point(data = plasma.model3cdiet.pred[I.bigres,], 
             color = "red", size = 4, shape = 24) +
  geom_point(data = plasma.model3cdiet.pred[I.bigD,], 
             color = "red", size = 4, shape = 23) +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = sqrt(cook.limit.model3cdiet)*c(-1, 1), color = "red") +
  geom_hline(yintercept = 2/sqrt(nrow(plasma.data))*c(-1, 1), color = "red", 
             linetype = "dashed") +
  ylab("DFBETAS_6(i)") +
  xlab("fiber") +
  labs(title = "Plasma: DFBETAS_6 vs fiber") +
  labs(caption = "y = sqrt(F_0.5) and 2/sqrt(n)") +
  theme(text = element_text(size = 18))

#dfbetas for beta_7 vs alcohol:
ggplot(plasma.model3cdiet.pred, aes(x = alcohol , y = df7)) +
  geom_point(size = 2) +
  geom_point(data = plasma.model3cdiet.pred[I.biglev,], 
             color = "red", size = 4, shape = 25) +
  geom_point(data = plasma.model3cdiet.pred[I.bigres,], 
             color = "red", size = 4, shape = 24) +
  geom_point(data = plasma.model3cdiet.pred[I.bigD,], 
             color = "red", size = 4, shape = 23) +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = sqrt(cook.limit.model3cdiet)*c(-1, 1), color = "red") +
  geom_hline(yintercept = 2/sqrt(nrow(plasma.data))*c(-1, 1), color = "red", 
             linetype = "dashed") +
  ylab("DFBETAS_7(i)") +
  xlab("alcohol") +
  labs(title = "Plasma: DFBETAS_7 vs alcohol") +
  labs(caption = "y = sqrt(F_0.5) and 2/sqrt(n)") +
  theme(text = element_text(size = 18))


#dfbetas for beta_8 vs cholesterol:
ggplot(plasma.model3cdiet.pred, aes(x = cholesterol , y = df8)) +
  geom_point(size = 2) +
  geom_point(data = plasma.model3cdiet.pred[I.biglev,], 
             color = "red", size = 4, shape = 25) +
  geom_point(data = plasma.model3cdiet.pred[I.bigres,], 
             color = "red", size = 4, shape = 24) +
  geom_point(data = plasma.model3cdiet.pred[I.bigD,], 
             color = "red", size = 4, shape = 23) +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = sqrt(cook.limit.model3cdiet)*c(-1, 1), color = "red") +
  geom_hline(yintercept = 2/sqrt(nrow(plasma.data))*c(-1, 1), color = "red", 
             linetype = "dashed") +
  ylab("DFBETAS_8(i)") +
  xlab("cholesterol") +
  labs(title = "Plasma: DFBETAS_8 vs cholesterol") +
  labs(caption = "y = sqrt(F_0.5) and 2/sqrt(n)") +
  theme(text = element_text(size = 18))


#dfbetas for beta_9 vs betadiet:
ggplot(plasma.model3cdiet.pred, aes(x = betadiet , y = df9)) +
  geom_point(size = 2) +
  geom_point(data = plasma.model3cdiet.pred[I.biglev,], 
             color = "red", size = 4, shape = 25) +
  geom_point(data = plasma.model3cdiet.pred[I.bigres,], 
             color = "red", size = 4, shape = 24) +
  geom_point(data = plasma.model3cdiet.pred[I.bigD,], 
             color = "red", size = 4, shape = 23) +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = sqrt(cook.limit.model3cdiet)*c(-1, 1), color = "red") +
  geom_hline(yintercept = 2/sqrt(nrow(plasma.data))*c(-1, 1), color = "red", 
             linetype = "dashed") +
  ylab("DFBETAS_9(i)") +
  xlab("betadiet") +
  labs(title = "Plasma: DFBETAS_9 vs betadiet") +
  labs(caption = "y = sqrt(F_0.5) and 2/sqrt(n)") +
  theme(text = element_text(size = 18))


#Present the plots where the influence is detected and comment on the results.

# 3.f ####
# backwards elim, criterion AIC
step(plasma.model3cdiet)


plasma.data$sex <- factor(plasma.data$sex,
                          levels = c(1, 2), 
                          c("Male", "Female")
)
plasma.data$smokstat <- factor(plasma.data$smokstat ,
                               levels = c(1, 2, 3), 
                               c("Never", "Former", "Current smoker")
)
plasma.data$bmicat <- factor(plasma.data$bmicat,
                             levels = c(1, 2, 3, 4), 
                             c("Underweight", "Normal", "Overweight", "Obese")
)

superfull.data <- plasma.data

count(superfull.data$vituse)
superfull.data$vituse <- relevel(plasma.data$vituse, "Yes, fairly often")

count(superfull.data$sex)
superfull.data$sex <- relevel(plasma.data$sex, "Male")


dietary.model <- lm(logBP~ age + vituse +  fiber +  cholesterol + betadiet, 
                    data = superfull.data)

superfull.model <- lm(formula = logBP ~ age + sex + smokstat + vituse + fiber + 
                        cholesterol + betadiet, data = superfull.data)


dietary.model <- lm(logBP~ age + vituse +  fiber +  cholesterol + betadiet, 
                         data = superfull.data)
null.model <- lm(logBP~1, data = superfull.data)
AIC(plasma.model3cdiet, plasma.dietarymodel)
BIC(plasma.model3cdiet, plasma.dietarymodel)

# beta estimates and conf int
summary(plasma.dietarymodel)
dietary.model$coefficients

# exp(beta) estimates and conf int
exp(confint(dietary.model))
exp(dietary.model$coefficients)

# The strong correlation pairs from 3.b is not present since fat and 
# calories have been removed from the model

# 3.g ####

# BIC criterion
step(dietary.model, 
     scope = list(lower = null.model, upper = superfull.model),
     direction = "both",
     k = log(nrow(plasma.data)))
stepBIC.model <- lm(formula = logBP ~ vituse + fiber + cholesterol, 
                    data = superfull.data)

# exp(beta) estimates and conf int
exp(confint(stepBIC.model))
betaBIC <- tibble::rownames_to_column(as.data.frame(t(exp(stepBIC.model$coefficients))))


# AIC criterion
step(dietary.model, 
     scope = list(lower = null.model, upper = superfull.model),
     direction = "both",
     k = 2)
stepAIC.model <- lm(formula = logBP ~ age + vituse + fiber + cholesterol + 
                      betadiet + sex, data = superfull.data)

# exp(beta) estimates and conf int
exp(confint(stepAIC.model))
betaAIC <- tibble::rownames_to_column(as.data.frame(t(exp(stepAIC.model$coefficients))))


#"Perform one version using AIC as criterion and another using BIC. Present the final models
#and a table with the resulting eb-estimates and their 95 % confidence intervals. Use one row
#for each variable that is present in either model and separate columns for the two models,
#leaving empty places if the variable is not present in that model. Comment on any interesting
#differences between the two models."

(df <- t(dplyr::full_join(betaAIC, betaBIC))) # Fuck this shit make the table in latex


# 3.h ####
(age.model.sum = summary(age.model))
(background.model.sum = summary(background.model))
(dietary.model.sum = summary(dietary.model))
(stepAIC.model.sum = summary(stepAIC.model))
(stepBIC.model.sum = summary(stepBIC.model))


metric <- c("R squared", "R squared adj")
age <- c(0.01847, 0.01532 )
background <- c(0.1642, 0.1506 )
dietary <- c(0.1634, 0.1471 )
stepAIC <- c(0.144, 0.1329 )
stepBIC <- c(0.1733, 0.1544 )

Rdf <- data.frame(metric, age, background, dietary, stepAIC, stepBIC)

#Maybe plot?


#"Compare the five models, Age, Background, Dietary, Step AIC, and Step BIC in a table presenting their R2 and Radj 2 .
#How much of the variability of log plasma beta-carotene can be explained using only the
#background variables? Using only the dietary variables? Which model is best according to
#R2
#adj. This is the Final model"

final.model = stepBIC.model

