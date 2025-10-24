---
title: "part3"
output: html_document
---

```{r}

library(ggplot2)

load("Data/weather.rda")
head(weather)
summary(weather)

# adding a binary for low rain levels (25 mm).
weather$lowrain <- as.numeric(weather$rain < 25)

#Fitted model from 2(b)
(model.2b <- glm(lowrain ~ temp, family = "binomial", data = weather))

```



```{r}
########### 3.(a). ###########  

# Plot lowrain against pressure and add a moving average. 
ggplot(data = weather, aes(x = pressure, y = lowrain)) + 
    geom_point() +
    geom_smooth(se = TRUE, linetype = "dashed") +
    theme(text = element_text(size = 14))


# Plot lowrain against pressure and add a moving average. 
# fit modell
(model.3a <- glm(lowrain ~ I(pressure-1012), family = "binomial", data = weather))
summary(model.3a)



#Report the β -estimates with 95 % confidence intervals, as well as the odds(ratio) eβ-estimates with confidence intervals.
model.3a.betas <- model.3a$coefficients
cbind(model.3a.betas,confint(model.3a))
#β -estimates with 95 % confidence intervals
#               model.3a.betas      2.5 %     97.5 %
# (Intercept)        -1.022943 -1.1692893 -0.8807596
# I(pressure - 1012)  0.131191  0.1035733  0.1600229

model.3a.expbetas <- exp(model.3a.betas)
cbind(model.3a.expbetas, exp(confint(model.3a)))
# Odds(ratio) eβ-estimates with confidence intervals.
#                    model.3a.expbetas     2.5 %   97.5 %
# (Intercept)                0.3595352 0.3105876 0.414468
# I(pressure - 1012)         1.1401855 1.1091271 1.173538



# Calculate the predicted probabilities and add them to the plot together with a 95 % confidence interval.

# Predict for plotting. phat = estimated probabilities p and logit = logodds with s.e. for constructing C.I.
model.3a.pred <- cbind(weather, 
                       phat = predict(model.3a, type = "response"),
                       logit = predict(model.3a, se.fit = TRUE))

# Remove unnecessary variable
model.3a.pred$logit.residual.scale <- NULL

#Calculate confidence intervals for the log odds
lambda <- qnorm(1 - 0.05/2)
model.3a.pred$logit.lwr <- model.3a.pred$logit.fit - lambda*model.3a.pred$logit.se.fit
model.3a.pred$logit.upr <- model.3a.pred$logit.fit + lambda*model.3a.pred$logit.se.fit

# transform the log-odds intervals into C.I. for odds
model.3a.pred$odds.lwr <- exp(model.3a.pred$logit.lwr)
model.3a.pred$odds.upr <- exp(model.3a.pred$logit.upr)

# transform the odds intervals into C.I. for p
model.3a.pred$p.lwr <- model.3a.pred$odds.lwr/(1 + model.3a.pred$odds.lwr)
model.3a.pred$p.upr <- model.3a.pred$odds.upr/(1 + model.3a.pred$odds.upr)

# plot the intervals:
ggplot(model.3a.pred, aes(x = pressure, y = lowrain)) +
  geom_point() +
  geom_smooth(se = TRUE, linetype = "dashed") +
  geom_line(aes(y = phat), color = "red", size = 1) +
  geom_ribbon(aes(ymin = p.lwr, ymax = p.upr), alpha = 0.2, color = "purple") +
  theme(text = element_text(size = 14))

```
```{r}
########### 3.(b). ###########  
# Calculate the leverage and plot them against air pressure, adding horizontal lines at 1/n, the minimal value, and 2(p + 1)/n. Also make sure the y-axis covers 0. 

(model.3a.n = nrow(model.3a.pred))
(model.3a.p = length(model.3a$coefficients))
model.3a.infl <- influence(model.3a)
model.3a.pred$v <- model.3a.infl$hat

plot.3b <- ggplot(data = model.3a.pred, 
                  aes(x = pressure, y = v)) +
                  geom_point() + 
                  geom_hline(yintercept  = 1/n, linetype = 'dashed', color = "red") + 
                  geom_hline(yintercept = 2*(p+1)/n, color  = "red") + 
                  ylim(-1e-3, 0.01)
plot.3b
#ggsave(
#  "Figures/fig3b.png",
#  device = "png")

# Are there any observations with extreme leverage?
# Answer: There are multiple high/extreme leverages (above 2*(p+1)/n) for saples with high pressure.


```



```{r}
########### 3.(c). ###########  
# Calculate the standardized deviance residuals for the model in 3.(a) and plot them against air pressure. Add horizontal lines at 0, ±2 and ±4. 

model.3a.pred$devres <- model.3a.infl$dev.res
model.3a.pred$devstd <- model.3a.pred$devres/sqrt(1 - model.3a.pred$v)
head(model.3a.pred)



I_highv <- which(model.3a.pred$devstd > 2)
plot.3c <- ggplot(data = model.3a.pred, aes(pressure, devstd, color = as.factor(lowrain))) +
  geom_point() +
  geom_point(data = model.3a.pred[I_highv, ], size = 3, color = "red", shape = 24) +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = c(-2, 2), color = "red", linetype = "dashed",
             size = 1) +
  geom_hline(yintercept = c(-4, 4), color = "red", linetype = "dotted",
             size = 1) +
  theme(text = element_text(size = 14))
plot.3c 



#ggsave(
#  "Figures/fig3c.png",
#  device = "png"
#)


# Are there any alarmingly large residuals?
# There are a a few alarmingly large residuals (devstd > 2) for observations with low pressure and lowrain = 1.
```


```{r}
########### 3.(d). ########### 
# Calculate Cook’s distance and plot them against air pressure, using different colors for low and not-low rain. Also add a horizontal line at 4/n. 

model.3a.pred$Dcook <- cooks.distance(model.3a)
head(model.3a.pred)

plot.3d <- ggplot(data = model.3a.pred, aes(x = pressure, y = Dcook, color=as.factor(lowrain))) + 
  geom_point(data = model.3a.pred[I_highv, ], size = 3, color = "red", shape = 24) +
  geom_point() + 
  geom_hline(yintercept = 4/n)
plot.3d





#ggsave( 
#  "Figures/fig3d.png",
#  device = "png"
#)

# Are there any observations that have had a large influence on the estimates? Are these observations the same as those that had the highest leverages?
# Answer: Multiple. The observations with large influence include all obeservations with high leverages seen in 3c.

```

```{r}

```


```{r}
########### 3.(f) ########### 
# Calculate RC2ox-Snell and RN2agelkerke for both models.

# Collect the log likelihoods L(betahat)
(loglik <- c(logLik(model.2b)[1], logLik(model.3a)[1]))
(collect <- data.frame(loglik))

# Retrieve R2CS_max (from the null model) needed for R2_N 
(model.0 <- glm(lowrain ~ 1, family = "binomial", data = weather))
logLik(model.0)
(lnL0 <- logLik(model.0)[1])
(R2CS_max <- 1 - (exp(lnL0))^(2/1091))

# calculate R2_CS:
(collect$R2CS <- 1 - (exp(lnL0 - loglik))^(2/1091))

# Canculate R2_N:
(collect$R2N <- collect$R2CS/R2CS_max)

# Show them as % with one decimal value:
round(100*collect[, c("R2CS", "R2N")], digits = 1)

# Results:R
#           R2CS  R2N
# model.2b  6.1	  8.8			
# model.3a  8.7	  12.5	

# Which model is best?
# Answer: Model 3a is the best due to having the highest R2CS and R2N values. Both are still far away from the maximum value for R2_CS (R2_CS_max)
#
```


```{r}
########### 3.(g) ########### 

# Calculate AIC and BIC for both models. 
bic <- BIC(model.2b, model.3a)
aic <- AIC(model.2b, model.3a)
(collect_AIC_BIC <- data.frame(aic, bic))

#Results
#         df  AIC      df  BIC
#model.2b	2 	1242.604	2	 1252.594
#model.3a	2	  1211.875	2	 1221.864

# Which model is best?
# Answer: The ”best” model is the one with the smallest AIC/BIC, hence model.3a for both AIC and BIC.

```


