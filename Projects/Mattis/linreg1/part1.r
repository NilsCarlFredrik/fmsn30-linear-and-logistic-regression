---
title: "part1"
output: html_document
---




```{r}
################ 0. (load data and packages) ##############
library(ggplot2)

load("Data/weather.rda") 
summary(weather)
head(weather)

```


```{r}

################ 1.(a) ##############
# plot samples
ggplot(data = weather, aes(x = temp, y = rain)) + geom_point()

# fit linear model with summary and confindence interval
model.1a <- lm(rain ~ temp, data = weather)
(sum.model.1a <- summary(model.1a))
confint(model.1a)

# Pred.ints and plot
model.1a.pred <- cbind(weather, pred.1a = predict(model.1a, interval = "prediction"))
head(model.1a.pred)

ggplot(data = model.1a.pred, aes(x = temp, y = rain)) +
  geom_point() +
  geom_smooth(method = lm) +
  geom_line(data = model.1a.pred, aes(y = pred.1a.lwr),color = "red", linetype = "dashed", size = 1) +
  geom_line(data = model.1a.pred, aes(y = pred.1a.upr),color = "red", linetype = "dashed", size = 1)

# basic residual analysis
# Residuals vs y-hat and plot
model.1a.pred$e <-model.1a$residuals
head(model.1a.pred)
lim.e.1a <- max(abs(model.1a.pred$e)) * c(-1, 1)

ggplot(data = model.1a.pred, aes(x = pred.1a.fit, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.1a) +
  geom_hline(yintercept = 0) +
  geom_vline(xintercept = 0, color = "orange") +
  xlab("fitted values") +
  ylab("residuals")

# QQ-plot  
ggplot(data = model.1a.pred, aes(sample = e)) +
  geom_qq() +
  geom_qq_line()

# Histogram
ggplot(data = model.1a.pred, aes(x = e)) +
  geom_histogram(bins = 20) +
  xlab("residuals") 
```


```{r}
################ 1.(b) ##############
ggplot(data = weather, aes(x = temp, y = log(rain))) +
  geom_point()

# fit log-linear model with summary and confindence interval
model.1b <- lm(log(rain) ~ temp, data = weather)
(sum.model.1b <- summary(model.1b))
confint(model.1b)

# Pred.ints. and plot
model.1b.pred <- cbind(weather, pred.1b = predict(model.1b, interval = "prediction"))
head(model.1b.pred)

ggplot(data = model.1b.pred, aes(x = temp, y = log(rain))) +
  geom_point() +
  geom_smooth(method = lm) +
  geom_line(data = model.1b.pred, aes(y = pred.1b.lwr), color = "red", linetype = "dashed", size = 1) +
  geom_line(data = model.1b.pred, aes(y = pred.1b.upr), color = "red", linetype = "dashed", size = 1)

# basic residual analysis
# Residuals vs y-hat and plot
model.1b.pred$e <-model.1b$residuals
head(model.1b.pred)
lim.e.1b <- max(abs(model.1b.pred$e)) * c(-1, 1)

ggplot(data = model.1b.pred, aes(x = pred.1b.fit, y = e)) +
  geom_point() +
  expand_limits(y = lim.e.1b) +
  geom_hline(yintercept = 0) +
  xlab("fitted values") +
  ylab("residuals")

# QQ-plot
ggplot(data = model.1b.pred, aes(sample = e)) +
  geom_qq() +
  geom_qq_line()

# Histogram
ggplot(data = model.1b.pred, aes(x = e)) +
  geom_histogram(bins = 20) +
  xlab("residuals") 
```



```{r}
################ 1.(d) ##############

#Back to original scale
# Model 1b: log(rain) = beta0 + beta1*temp
# Then we get rain = exp(beta0) * (exp(beta1))^temp

# B-estimates of model 1a
cbind(beta = model.1a$coefficients, confint(model.1a))

# B-estimates of model 1b
cbind(beta = model.1b$coefficients, confint(model.1b))

# B-estimates adjusted to original scale. This shows: exp(beta0) and exp(beta1)
cbind(expbeta = exp(model.1b$coefficients), exp(confint(model.1b)))
# According to model 1b, the expected precipitation increases by 1.033937 when temperature increases by 1 ◦C.

#adding conf.interval to prediction
model.1b.pred <- cbind(model.1b.pred, conf.1b = predict(model.1b, interval = "confidence"))
head(model.1b.pred)


#plot with original scale
ggplot(data = weather, aes(x = temp, y = rain)) +
  geom_point()  +
  geom_line(data = model.1b.pred, aes(y = exp(conf.1b.fit)), color = "blue") +
  geom_ribbon(data = model.1b.pred, aes(ymin = exp(conf.1b.lwr), ymax = exp(conf.1b.upr)), alpha = 0.2) + 
  geom_line(data = model.1b.pred, aes(y = exp(pred.1b.lwr)), color = "red", linetype = "dashed", size = 1) +
  geom_line(data = model.1b.pred, aes(y = exp(pred.1b.upr)), color = "red", linetype = "dashed", size = 1)





```


```{r}
################ 1.(e) ##############

# Plot of precipitation against temperature together with model 1b including conf. interval and pred. interval
ggplot(data = weather, aes(x = temp, y = log(rain))) +
  geom_point() +
  geom_line(data = model.1b.pred, aes(y = conf.1b.fit), color = "blue") +
  geom_ribbon(data = model.1b.pred, aes(ymin = conf.1b.lwr, ymax = conf.1b.upr), alpha = 0.2) + 
  geom_line(data = model.1b.pred, aes(y = pred.1b.lwr), color = "red", linetype = "dashed", size = 1) +
  geom_line(data = model.1b.pred, aes(y = pred.1b.upr), color = "red", linetype = "dashed", size = 1)
```

```{r}
################ 1.(f) ##############

x0.1b <- data.frame(temp = c(5))
cbind(x0.1b, exp(predict(model.1b, x0.1b, interval = "prediction")))

# Precipitation expected to be between (8.096201, 146.2836) (mm) for 95% of the months that has an average temperature of 5◦C.


```

