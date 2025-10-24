---
title: "proj2part1"
output: html_document
---

```{r}
load('weather.rda') 
weather$lowrain <- as.numeric(weather$rain < 25)
library(ggplot2)
```

```{r}
plot.0 <- ggplot(data = weather, aes(x = lowrain, y = rain)) + 
  geom_point()
plot.0
```

# 1 a) 
estimate of the probability of lowrain: 0.2868928
```{r}
mean(weather$lowrain)
```

# 1 b) 
```{r}
model.1b <- glm(lowrain~1, data = weather, family = 'binomial')
summary(model.1b)
print('beta:')
(beta <- model.1b$coefficients)
print('confint beta')
(confint.beta <- confint(model.1b))
print('odds')
(odds <- exp(beta))
print('confint odds')
(confint.odds <- exp(confint.beta))
print('probability of sucess')
(prob <- exp(beta) / (1 + exp(beta)))
print('probability confints')
(confint.prob <- exp(confint.beta)/(1 + exp(confint.beta)))
```

# 2a) 
it seems quite reasonable to use the temperature as a covariate of whether the rain will be low or not. the probability of lowrain seems to decrease as the temperature increases, until around 15 degC where the probability starts to increase again 
```{r}
plot.2a <- ggplot(data = weather, aes(x = temp, y = lowrain)) +
  geom_point() + 
  geom_smooth(method = loess)
plot.2a
ggsave(
  "Figures/fig2c.png",
  device = "png"
)
```

# 2b) 
the wald test gives a P-value of 1.27e-14 indicating that there is a statistically significant relationship between the success probability and the temperature. 

the odds ratio for the temperature parameter is 0.9288, which means that the odds will decrease by a bit more than 7% if the temperature is increased 1degC. if the temperature is decreased by 1degC the odds will be miltiplied by a factor 1/0.9288, i.e. slightly more than a 7% increase
```{r}
model.2b <- glm(lowrain~temp, data = weather, family = 'binomial')
summary(model.2b)
print('beta:')
(beta <- model.2b$coefficients)
print('confint beta')
(confint.beta <- confint(model.2b))
print('odds ratio')
(oddsratio <- exp(beta))
print('odds ratio confint')
(confint.oddsratio <- exp(confint.beta))
```

# 2 c)
the estimated probability is given by the sigmoid function with beta*x as parameters. since this is not a linear function we do not get the same additive change in probability and since the function is not symmetric in x we do not get the same relative change in probability. 
```{r}
pred.df <- data.frame(cbind(temp = c(-9, -10, 9, 10)))
pred.df <- cbind(pred.df, 
                 phat = predict(model.2b, 
                                newdata = pred.df, 
                                type = 'response', 
                                se.fit = TRUE))
pred.df$phat.residual.scale <- NULL
(lambda <- qnorm(1 - 0.05/2))
pred.df$phat.lwr <- pred.df$phat.fit - lambda*pred.df$phat.se.fit
pred.df$phat.upr <- pred.df$phat.fit + lambda*pred.df$phat.se.fit
```

# 2 d) 
```{r}
weather.pred <- cbind(weather, 
                 phat = predict(model.2b, 
                                type = 'response',
                                se.fit = TRUE))
weather.pred$phat.residual.scale <- NULL
(lambda <- qnorm(1 - 0.05/2))
weather.pred$phat.lwr <- weather.pred$phat.fit - lambda*weather.pred$phat.se.fit
weather.pred$phat.upr <- weather.pred$phat.fit + lambda*weather.pred$phat.se.fit
###########
plot.2d <- plot.2a + 
  geom_line(data = weather.pred, aes(y = phat.fit), color = "red", size = 1) +
  geom_ribbon(data = weather.pred, aes(ymin = phat.lwr, ymax = phat.upr), alpha = 0.2) 
plot.2d
ggsave(
  "Figures/fig2d.png",
  device = "png"
)
```

# 2 e) 
```{r}
n = nrow(weather.pred)
p = length(model.2b$coefficients)
infl <- influence(model.2b)
weather.pred$v <- infl$hat 
plot.2e <- ggplot(data = weather.pred, 
                  aes(x = temp, y = v)) +
  geom_point() + 
  geom_hline(yintercept  = 1/n, linetype = 'dashed', color = "red") + 
  geom_hline(yintercept = 2*(p+1)/n, color  = "red") + 
  ylim(-1e-3, 0.01)
plot.2e
ggsave(
  "Figures/fig2e.png",
  device = "png"
)
```

#2 f) 
```{r}
weather.pred$pearson <- infl$pear.res
weather.pred$stdres <- weather.pred$pearson/sqrt(1 - weather.pred$v)
weather.pred$devres <- infl$dev.res
weather.pred$devstd <- weather.pred$devres/sqrt(1 - weather.pred$v)

plot.2f <- ggplot(data = weather.pred, aes(x = temp, y = devstd)) + 
  geom_point()+ 
  geom_hline(yintercept = 2, color = "red") + 
  geom_hline(yintercept = -2, color = "red") + 
  geom_hline(yintercept = 4, color = "red", linetype = "dashed") + 
  geom_hline(yintercept = -4, color = "red", linetype = "dashed")
plot.2f
ggsave(
  "Figures/fig2f.png",
  device = "png"
)
```

# 2 g)
```{r}
weather.pred$Dcook <- cooks.distance(model.2b)
plot.2f <- ggplot(data = weather.pred, aes(x = temp, y = Dcook, color = as.factor(lowrain))) + 
  geom_point() + 
  geom_hline(yintercept = 4/n)
plot.2f
ggsave(
  "Figures/fig2g.png",
  device = "png"
)

```

