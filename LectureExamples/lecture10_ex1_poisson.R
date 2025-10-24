## Lecture 10, Example 1
# Poisson regression
# 4/5-21. AL

library(ggplot2)

## Plot some Poisson-distributions:

# dpois(k, m) = Pr(Y = k) when Y is Po(m)
Py <- data.frame(
  y = rep(seq(0, 20), 4),
  mu = c(rep(0.2, 21), rep(1, 21), rep(5, 21), rep(10, 21)),
  label = c(rep("m = 0.2", 21), rep("m = 1", 21),
            rep("m = 5", 21), rep("m = 10", 21)))
Py$prob <- dpois(Py$y, Py$mu)

# geom_col() plots columns of the specified height
# position = "dodge" places the columns side-by-side
ggplot(Py, aes(y, prob, fill = label)) +
  geom_col(position = "dodge") +
  labs(title = "Some Poisson distributions",
       fill = "Mean",
       y = "probability") +
  theme(text = element_text(size = 18))

# Poisson-regression ####

#read the data from a comma separated (csv) file on the net.
award <- read.csv("https://stats.idre.ucla.edu/stat/data/poisson_sim.csv")
head(award)
summary(award)

# give the programs their correct factor labels, not numbers
award$prog <- factor(
  award$prog, 
  levels = c(1, 2, 3), 
  labels = c("General", "Academic", "Vocational"))

# Make a frequency table of the number of awards:
(award.table <- table(award$num_awards))

(award.df <- data.frame(
  num_awards = as.numeric(names(award.table)),
  award.table))
award.df$prob <- award.df$Freq / sum(award.df$Freq)
award.df$Var1 <- NULL
award.df$model <- "Observed"
award.df

# Calculate the average number of awards
(mu <- mean(award$num_awards))
# and a variance estimates s2 = sum(x_i - mu)^2/(n-1)
var(award$num_awards)

award.df2 <- award.df
award.df2$prob <- dpois(award.df2$num_awards, mu)
award.df2$model <- "Poisson"

award.df <- rbind(award.df, award.df2)

ggplot(award.df, aes(num_awards, prob, fill = model)) +
  geom_col(position = "dodge") +
  labs(title = "Distribution of awards",
       x = "number of awards",
       y = "relative frequency") +
  theme(text = element_text(size = 18))

# by program
table(award$prog, award$num_awards)
aggregate(num_awards ~ prog, data = award, FUN = mean)
aggregate(num_awards ~ prog, data = award, FUN = var)
# large variance in Academic. Need maths?
# variance larger than the mean. Might be explained by covariates?

# Fit a poisson regression model ####
(model.award <- glm(num_awards ~ prog + math, family = "poisson", data = award))
summary(model.award)
cbind(summary(model.award)$coefficients, ci = confint(model.award))
cbind(exp(model.award$coefficients), exp(confint(model.award)))

# differences between programs:
beta <- model.award$coefficients
exp(beta[1] + beta[2])
exp(beta[1] + beta[3])
# compared to the general program and for fixed final math exam, 
# students from the academic program get about 3 times more awards.

# For a fixed study program, a unit increase in the students maths grade
# predicts a 7% increase (from 1 to 1.07) in the number of awards. Or, should 
# the students population get on average an increase of 10 points in the
# maths grade (for fixed program), we would have an increase of awards equal 
# to exp(10*0.07)=2, that is double the awards

# estimated mu with confidence interval using xbeta####
pred.award <- cbind(
  award,
  muhat = predict(model.award, type = "response"),
  xb = predict(model.award, se.fit = TRUE))
pred.award$xb.residual.scale <- NULL

pred.award$xb.lwr <- pred.award$xb.fit - 1.96*pred.award$xb.se.fit
pred.award$xb.upr <- pred.award$xb.fit + 1.96*pred.award$xb.se.fit
pred.award$mu.lwr <- exp(pred.award$xb.lwr)
pred.award$mu.upr <- exp(pred.award$xb.upr)
head(pred.award)

ggplot(pred.award, aes(math, num_awards, color = prog)) +
  geom_jitter(height = 0.1, width = 0) +
  geom_line(aes(y = muhat), size = 1) +
  geom_ribbon(aes(ymin = mu.lwr, ymax = mu.upr), alpha = 0.1) +
  labs(title = "Expected number of awards",
       caption = "95% confidence interval",
       color = "program") +
  theme(text = element_text(size = 18)) +
  facet_wrap(~ prog)

# Deviance test against null model:
model.award$null.deviance - model.award$deviance
qchisq(1 - 0.05, model.award$df.null - model.award$df.residual)

# Deviance test against removing prog:
model.math <- update(model.award, . ~ . - prog)
model.math$deviance - model.award$deviance
qchisq(1 - 0.05, model.math$df.residual - model.award$df.residual)

anova(model.math, model.award)
qchisq(1 - 0.05, 2)
pchisq(model.math$deviance - model.award$deviance,
       model.math$df.residual - model.award$df.residual,
       lower.tail = FALSE)

# Influence measures:
infl.award <- influence(model.award)
pred.award$v <- infl.award$hat
pred.award$devres <- infl.award$dev.res
pred.award$std.devres <- pred.award$devres/sqrt(1 - pred.award$v)
pred.award$D <- cooks.distance(model.award)

# leverage####
ggplot(pred.award, aes(math, v, color = prog)) +
  geom_point(size = 2) +
  geom_hline(yintercept = 2*(length(model.award$coefficients))/nrow(award), 
             color = "red") +
  labs(title = "Leverage",
       color = "program", caption = "horizontal line = 2(p+1)/n") +
  theme(text = element_text(size = 18)) +
  facet_wrap(~ prog)

# std dev res####
ggplot(pred.award, aes(math, std.devres, color = prog)) +
  geom_point(size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", size = 1) +
  geom_hline(yintercept = c(-2, 2), linetype = "dashed", size = 1) +
  geom_hline(yintercept = c(-3, 3), linetype = "dotted", size = 1) +
  labs(title = "Standardized deviance residuals",
       color = "program") +
  theme(text = element_text(size = 18)) +
  facet_wrap(~ prog)

# Cook's D####
ggplot(pred.award, aes(math, D, color = prog)) +
  geom_point(size = 2) +
  geom_hline(yintercept = 4/nrow(award), color = "red") +
  labs(title = "Cook's distance",
       color = "program", caption = "horizontal line = 4/n") +
  theme(text = element_text(size = 18)) +
  facet_wrap(~ prog)
  
# prediction intervals using bootstrap####
# see poisson_bootstrap_predint.R for generating the data.
# See boot_poisson.R for the function.
load("Data/award_predint.RData")
head(award.predint)

ggplot(pred.award, aes(math, num_awards, color = prog)) +
  geom_point() +
  geom_line(aes(y = muhat)) +
  geom_ribbon(aes(ymin = mu.lwr, ymax = mu.upr), alpha = 0.1) +
  geom_line(data = award.predint, aes(y = pred.lwr), size = 1) +
  geom_line(data = award.predint, aes(y = pred.upr), size = 1) +
  labs(title = "Expected number of awards",
       caption = "95% conf.int. and 95% bootstrap pred.int.") +
  theme(text = element_text(size = 18)) +
  facet_wrap(~ prog)

# Read more at http://stats.idre.ucla.edu/r/dae/poisson-regression/
