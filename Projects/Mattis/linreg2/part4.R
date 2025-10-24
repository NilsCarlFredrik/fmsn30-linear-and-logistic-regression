---
title: "part4"
output: html_document
---

```{r}
# import packges
library(ggplot2)

load("Data/weather.rda")
head(weather)
summary(weather)

```


```{r}
########### 4.(a) ###########
#Fit a model with both temperature, pressure-1012 , an interaction between them, as well as the location variable (without interaction). Don’t forget to set a suitable reference category.

summary(weather$location)
# Lund Uppsala  Abisko 
 #   207     738     146 
# Uppsala is the most suitable reference category (has by far the most observations). This can be changed by using relevel when fitting the model.

# adding a binary for low rain levels (25 mm).
weather$lowrain <- as.numeric(weather$rain < 25)
library(ggplot2)
model.2b <- glm(lowrain ~ temp, data = weather, 
                family = "binomial")
model.3a <- glm(lowrain ~I(pressure-1012), data = weather,
                family = "binomial")
weather$location <- relevel(weather$location, "Uppsala")
model.4a <- glm(lowrain ~ temp*I(pressure - 1012) + location,
                data = weather, family = "binomial")
model.4a.pred <- cbind(weather, 
                       phat = predict(model.4a, type = "response"),
                       logit = predict(model.4a, se.fit = TRUE))  #logit for future parts


# Test, using a suitable test, whether this model is significantly better than the model with only temperature, 2.(b). Also test whether this model is significantly better than the model with only air pressure, 3.(a).

qchisq(.95, df=4) # df is 4 for both tests. Chisq = 9.487729
anova(model.2b, model.4a) # temp model and extended model
# Deviance = 232.88 > 9.487729.
# Reject H0 at α = 0.05 significance level. Yes, model 4a is better than model 2b.

anova(model.3a, model.4a) # pressure model and extended model
# Deviance = 202.15 > 9.487729.
# Reject H0 at α = 0.05 significance level. Yes, model 4a is better than model 3a.



```

```{r}
########### 4.(b) ###########

plot.4a <- ggplot(data = model.4a.pred, aes(x = temp, y = phat))+
  geom_point(aes(color = pressure)) + 
  scale_color_viridis_c() + 
  facet_wrap(~location) + 
  ylab("predicted probabilities") + 
  geom_point(aes(y = lowrain))
plot.4a 
#ggsave(
#  "Figures/fig4a.png",
#  device = "png"
#)

plot.4a_2 <- ggplot(data = model.4a.pred, aes(x = pressure,
                                            y = phat))+
  geom_point(aes(color = temp)) + 
  scale_color_viridis_c() + 
  facet_wrap(~location) + 
  ylab("predicted probabilities")+ 
  geom_point(aes(y = lowrain))
plot.4a_2 
#ggsave(
#  "Figures/fig4a_2.png",
#  device = "png"
#)
```


```{r}
########### 4.(c) ###########
lund.idx = which(weather$location == "Lund")
model.4c <- glm(lowrain ~temp * I(pressure-1012), 
                data = weather[lund.idx, ],
                family = "binomial")
model.4c$coefficients
confint(model.4c)
exp(model.4c$coefficients)
exp(confint(model.4c))
```


```{r}
########### 4.(d) ###########
step(model.4c, k = log(nrow(weather[lund.idx, ])))

infl <- influence(model.4a)
model.4a.pred$v <- infl$hat 
model.4a.pred$devres <- infl$dev.res
model.4a.pred$devstd <- model.4a.pred$devres/sqrt(1 - model.4a.pred$v)
model.4a.pred$xb <- predict(model.4a)
plot.4d_1 <- ggplot(data = model.4a.pred, aes(x = xb, y = devstd)) + 
  geom_point() + 
  geom_hline(yintercept = 2, color = "red") + 
  geom_hline(yintercept = -2, color = "red") + 
  geom_hline(yintercept = 4, color = "red", linetype = "dashed") + 
  geom_hline(yintercept = -4, color = "red", linetype = "dashed")

plot.4d_1
#ggsave(
 # "Figures/fig4d1.png",
#  device = "png"

plot.4d_2 <- ggplot(data = model.4a.pred, aes(x = temp, y = devstd)) + 
  geom_point() + 
  geom_hline(yintercept = 2, color = "red") + 
  geom_hline(yintercept = -2, color = "red") + 
  geom_hline(yintercept = 4, color = "red", linetype = "dashed") + 
  geom_hline(yintercept = -4, color = "red", 
             linetype = "dashed")+
  geom_point(aes(color = pressure)) + 
  scale_color_viridis_c() 

plot.4d_2
#ggsave(
 # "Figures/fig4d_2.png",
  #device = "png"
#)

plot.4d_3 <- ggplot(data = model.4a.pred, aes(x = pressure, y = devstd)) + 
  geom_point() + 
  geom_hline(yintercept = 2, color = "red") + 
  geom_hline(yintercept = -2, color = "red") + 
  geom_hline(yintercept = 4, color = "red", linetype = "dashed") + 
  geom_hline(yintercept = -4, color = "red", 
             linetype = "dashed")+
  geom_point(aes(color = temp)) + 
  scale_color_viridis_c() 

plot.4d_3
#ggsave(
#  "Figures/fig4d_3.png",
#  device = "png"
#)
```

```{r}
########### 4.(e) ###########


model.4a.pred$Dcook <- cooks.distance(model.4a)
head(model.4a.pred)
summary(model.4a.pred)

plot.4e <- ggplot(data = model.4a.pred, aes(x = phat, y = Dcook, color=as.factor(lowrain))) + 
  geom_point() + 
  geom_hline(yintercept = 4/1091)
plot.4e

plot.4e_1 <- ggplot(data = model.4a.pred, aes(x = temp, y = Dcook, color=as.factor(lowrain))) + 
  geom_point(aes(color = pressure)) + 
    scale_color_viridis_c() + 
  geom_hline(yintercept = 4/1091)
plot.4e_1

plot.4e_2 <- ggplot(data = model.4a.pred, aes(x = temp, y = Dcook, color=as.factor(lowrain))) + 
  geom_point(aes(color = pressure)) + 
    scale_color_viridis_c() + 
  geom_hline(yintercept = 4/1091)+
  facet_wrap(~ location)
plot.4e_2

plot.4e_3 <- ggplot(data = model.4a.pred, aes(x = pressure, y = Dcook, color=as.factor(lowrain))) + 
  geom_point(aes(color = temp)) + 
    scale_color_viridis_c() + 
    geom_hline(yintercept = 4/1091)
plot.4e_3

plot.4e_4 <- ggplot(data = model.4a.pred, aes(x = pressure, y = Dcook, color=as.factor(lowrain))) + 
  geom_point(aes(color = temp)) + 
    scale_color_viridis_c() + 
  geom_hline(yintercept = 4/1091)+
  facet_wrap(~ location)
plot.4e_4



```

```{r}
########### 4.(f) ###########
(model.0 <- glm(lowrain ~ 1, family = "binomial", data = weather))

# Pseudo R2
# Calculating RC2ox-Snell and RN2agelkerke for null model, model 2b, model 3a and model 4a.

# Collect the log likelihoods L(betahat)
loglik <- c(logLik(model.0)[1], logLik(model.2b)[1], logLik(model.3a)[1], logLik(model.4a)[1])
collect <- data.frame(loglik)

# Retrieve R2CS_max (from the null model) needed for R2_N. With n=1091
lnL0 <- logLik(model.0)[1]
(R2CS_max <- 1 - (exp(lnL0))^(2/1091))

# calculate R2_CS (With n=1091)
collect$R2CS <- 1 - (exp(lnL0 - loglik))^(2/1091)

# Canculate R2_N:
collect$R2N <- collect$R2CS/R2CS_max

# Show them as % with one decimal value:
round(100*collect[, c("R2CS", "R2N")], digits = 1)

#           R2CS  R2N
#model.0    0.0	  0.0			
#model.2b   6.1 	8.8			
#model.3a   8.7 	12.5			
#model.4a   24.2	34.6	
# Answer: Model.4a is better than both model 2b and 3a (due to higher R2CS and R2N)

```

```{r}
########### 4.(g) ###########
# BIC AND AIC
bic <- BIC(model.0, model.2b, model.3a, model.4a)
aic <- AIC(model.0, model.2b, model.3a, model.4a)
(collect_AIC_BIC <- data.frame(aic, bic))
#         df AIC      df BIC
#model.2b	2	1242.604	2	1252.594
#model.3a	2	1211.875	2	1221.864
#model.4a	6	1017.724	6	1047.693 
#
# Answer: Model.4a is better than both model 2b and 3a (due to low AIC and BIC values)
```



