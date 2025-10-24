---
title: "part2"
output:
  pdf_document: default
  html_document: default
editor_options: 
  chunk_output_type: console
---

```{r}
################ 0. (load data and packages) ##############
library(ggplot2)

load("Data/weather.rda") 
summary(weather)
head(weather)

```



```{r}
################ 2.1 Temperature again ##############
################ 2 (a) ##############

# fit log-linear model with summary and confindence interval
model.1b <- lm(log(rain) ~ temp, data = weather)
(sum.model.1b <- summary(model.1b))
# The p-value for beta1=0 (temp) is <2e-16 << 0.05. 
# Yes, there is a signficant relationship.
```


Does it look like there might be a strong linear relationship between temperature and pressure, that might cause problems?

```{r}
################  2.2 Temperature and pressure ################ 
################ 2 (b) ##############

# rain vs temp
ggplot(weather, aes(x = temp , y = rain)) + geom_point() + geom_smooth(se = FALSE)

# pressure vs rain
ggplot(weather, aes(x = rain, y = pressure)) + geom_point() + geom_smooth(se = FALSE)
# Some kind of relationship is apparent. 
ggplot(weather, aes(x = log(rain), y = pressure)) + geom_point() + geom_smooth(se = FALSE)
# It does seem to be a linear relationship between precipitation and air pressure.

# temp vs pressure
ggplot(weather, aes(x = temp, y = pressure)) + geom_point() + geom_smooth(se = FALSE)
# A linear relationship is apparent. This migh cause problem if the covariates in the system are not lineary independent.In a case of linear dependency the system lack an unique solution.

```


```{r}
################ 2 (c) ##############
# fit linear model
model.2c <- lm(log(rain) ~ temp + pressure, data = weather)

# betas and conf.interval
cbind(beta = model.2c$coefficients, confint(model.2c))

# 
(sum.model.2c <- summary(model.2c))
# The p-value for beta2=0 (pressure) is <2e-16 << 0.05.
```


```{r}
################ 2 (d) ##############

# basic residual analysis
model.2c.pred <- cbind(weather,
        conf = predict(model.2c, interval = "confidence"),
        pred = predict(model.2c, interval = "prediction"),
        e = residuals(model.2c))
head(model.2c.pred)
lim.e.2c <- max(abs(model.2c.pred$e)) * c(-1, 1)

# Residuals vs fitted values plot
ggplot(data = model.2c.pred, aes(x = conf.fit, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.2c) +
  geom_hline(yintercept = 0)

# Residuals vs temperature plot
ggplot(data = model.2c.pred, aes(x = temp, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.2c) +
  geom_hline(yintercept = 0)

# Residuals vs pressure plot
ggplot(data = model.2c.pred, aes(x = pressure, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.2c) +
  geom_hline(yintercept = 0)

# QQ-plot
ggplot(data = model.2c.pred, aes(sample = e)) +
  geom_qq() +
  geom_qq_line()


###### same plots for model 1b:#########
model.1b <- lm(log(rain) ~ temp, data = weather)
model.1b.pred <- cbind(weather,
        conf = predict(model.1b, interval = "confidence"),
        pred = predict(model.1b, interval = "prediction"),
        e = residuals(model.1b))
lim.e.1b <- max(abs(model.1b.pred$e)) * c(-1, 1)

# Residuals vs y-hat and plot
ggplot(data = model.1b.pred, aes(x = conf.fit, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.1b) +
  geom_hline(yintercept = 0)

# Residuals vs temperature plot
ggplot(data = model.1b.pred, aes(x = temp, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.1b) +
  geom_hline(yintercept = 0)

# Residuals vs pressure plot
ggplot(data = model.1b.pred, aes(x = pressure, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.1b) +
  geom_hline(yintercept = 0)

# QQ-plot
ggplot(data = model.1b.pred, aes(sample = e)) +
  geom_qq() +
  geom_qq_line()



### HAVE THEY IMPROVED?
```


```{r}
################ 2 (e) ##############

#Explain how, according to this model, the precipitation changes when the temperature increases by 1 ◦C, on average. Compare with the result in 1.(d). Are the results substantially different?

#Back to original scale
# Model 1b: log(rain) = beta0 + beta1*temp + beta2*pressure
# Then we get rain = exp(beta0) * (exp(beta1))^temp * (exp(beta2))^pressure 

# B-estimates of model 1b
cbind(beta = model.2c$coefficients, confint(model.2c))

# B-estimates adjusted to original scale. This shows: exp(beta0), exp(beta1) and exp(beta2)
cbind(expbeta = exp(model.2c$coefficients), exp(confint(model.2c)))

# Accroding to model 2c, the expected precipitation increases by 4.1272 % when temperature increases by 1 ◦C (on average).
# This is slightly more than in model 1b (1.033937).
# Comparison in conf.int:
#     low       high
# 1b: 1.028136  1.03977
# 2c: 1.035968  1.046603
```


```{r}
################ 2 (f) ##############
# According to model 2c, the expected precipitation decreases by 68.57172 % (mm) when the air pressure increases by 20 hPa (on average).

#Conf int
#                 expbeta        2.5 %       97.5 %
# pressure    9.437697e-01 9.372774e-01 9.503070e-01    



```

```{r}

############### 2 (g) #################

# Our model: rain = exp(beta0) * (exp(beta1))^temp * (exp(beta2))^pressure
# Now we set temp to 5*C and pressure at 1000 hPa and 1020 hPa and calculate estimates with conf intervals.

x <- data.frame(temp = c(5,5),pressure = c(1000,1020))
cbind(x, exp(predict(model.2c, x, interval = "confidence")))


```


```{r}

######### 2 (e) ##########

# Fit a model with interaction term temp*pressure is added.

(model.2h.prefit <- lm(log(rain) ~ temp + pressure + temp*pressure, data = weather))
(sum.model.2h.prefit <- summary(model.2h.prefit))
cbind(beta = model.2h.prefit$coefficients, confint(model.2h.prefit))

# refit with temp*I(pressure-1012)

model.2h <- lm(log(rain) ~ temp + I(pressure-1012) + temp*I(pressure-1012), data = weather)
(sum.model.2h <- summary(model.2h))
cbind(beta = model.2h$coefficients, confint(model.2h))

```

```{r}
############### 2.(j) ###########

# basic residual analysis
model.2h.pred <- cbind(weather,
        conf = predict(model.2h, interval = "confidence"),
        pred = predict(model.2h, interval = "prediction"),
        e = residuals(model.2h))
head(model.2h.pred)
lim.e.2h <- max(abs(model.2h.pred$e)) * c(-1, 1)

# Residuals vs fitted values plot
ggplot(data = model.2h.pred, aes(x = conf.fit, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.2h) +
  geom_hline(yintercept = 0)

# Residuals vs temperature plot
ggplot(data = model.2h.pred, aes(x = temp, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.2h) +
  geom_hline(yintercept = 0)

# Residuals vs pressure plot
ggplot(data = model.2h.pred, aes(x = pressure, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.2h) +
  geom_hline(yintercept = 0)

# QQ-plot
ggplot(data = model.2h.pred, aes(sample = e)) +
  geom_qq() +
  geom_qq_line()


###### same plots for model 1b:#########
model.1b <- lm(log(rain) ~ temp, data = weather)
model.1b.pred <- cbind(weather,
        conf = predict(model.1b, interval = "confidence"),
        pred = predict(model.1b, interval = "prediction"),
        e = residuals(model.1b))
lim.e.1b <- max(abs(model.1b.pred$e)) * c(-1, 1)

# Residuals vs y-hat and plot
ggplot(data = model.1b.pred, aes(x = conf.fit, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.1b) +
  geom_hline(yintercept = 0)

# Residuals vs temperature plot
ggplot(data = model.1b.pred, aes(x = temp, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.1b) +
  geom_hline(yintercept = 0)

# Residuals vs pressure plot
ggplot(data = model.1b.pred, aes(x = pressure, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.1b) +
  geom_hline(yintercept = 0)

# QQ-plot
ggplot(data = model.1b.pred, aes(sample = e)) +
  geom_qq() +
  geom_qq_line()

```
```{r}
####### 2.(k) #########

# model is now log(rain) = beta0 + beta1*temp + beta1*I(pressure-1012) + beta3*temp*I(temp-1012)


cbind(beta = model.2h$coefficients, confint(model.2h))
cbind(expbeta = exp(model.2h$coefficients), exp(confint(model.2h)))

# the rain increases by 


```

```{r}
######## 2.(l) ##########
x <- data.frame(temp = c(10,-10,10,-10),pressure = c(1000,1000,1020,1020))
cbind(x, exp(predict(model.2h, x, interval = "confidence")))

```

```{r}

######## 2.(m) ##########

# no. of observations in each loc

data.frame(table(weather$location))



```

```{r}

####### 2.(n) ############

my.data = weather
my.data$location <- relevel(weather$location, "Uppsala")
model.2n <- lm(log(rain) ~ temp + I(pressure-1012) + temp*I(pressure-1012) + location, data = my.data)
(sum.model.2n <- summary(model.2n))
cbind(beta = model.2n$coefficients, confint(model.2n))

```

```{r}

#### 2.(p) #####

# Residuals and QQs

# basic residual analysis
model.2n.pred <- cbind(weather,
        conf = predict(model.2n, interval = "confidence"),
        pred = predict(model.2n, interval = "prediction"),
        e = residuals(model.2n))
head(model.2n.pred)
lim.e.2n <- max(abs(model.2n.pred$e)) * c(-1, 1)

# Residuals vs fitted values plot
ggplot(data = model.2n.pred, aes(x = conf.fit, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.2n) +
  geom_hline(yintercept = 0)+
  facet_wrap(~ location)

# Residuals vs temperature plot
ggplot(data = model.2n.pred, aes(x = temp, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.2n) +
  geom_hline(yintercept = 0)+
  facet_wrap(~ location)

# Residuals vs pressure plot
ggplot(data = model.2n.pred, aes(x = pressure, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.2n) +
  geom_hline(yintercept = 0)+
  facet_wrap(~ location)

# QQ-plot for all locations
ggplot(data = model.2n.pred, aes(sample = e)) +
  geom_qq() +
  geom_qq_line()

# QQ-plot fpr locations separately
ggplot(data = model.2n.pred, aes(sample = e)) +
  geom_qq() +
  geom_qq_line()+
  facet_wrap(~ location)



```

