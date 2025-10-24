library(ggplot2)
load("Lab3/data/Pb_all.rda")
Pb.data <- Pb_all
# Number of observations at each location

# 3.A ####

summary(Pb.data)
head(Pb.data)
# 3.A(a)
Pb.data["year0"] = I(Pb.data[c("year")] - 1975)
(Pb.data.lmN <- lm(Pb~year0, data = Pb.data[c("year0", "Pb")]))
Pb.data["logPb"] = log(Pb.data["Pb"])
(Pb.data.logmodel <- lm(logPb~year0, data = Pb.data[c("year0", "logPb")]))

head(Pb.data)

Pb.data.predL <- cbind(
  Pb.data, 
  fit = predict(Pb.data.lmN),
  r = rstudent(Pb.data.lmN))
head(Pb.data.predL)

Pb.data.predLog <- cbind(
  Pb.data, 
  fit = predict(Pb.data.logmodel),
  r = rstudent(Pb.data.logmodel))
head(Pb.data.predLog)

# leverage####
Pb.data.predL$v <- influence(Pb.data.lmN)$hat
head(Pb.data.predL)

Pb.data.predLog$v <- influence(Pb.data.logmodel)$hat
head(Pb.data.predLog)

# Check if leverage (v) is identical for both models
identical(Pb.data.predL["v"], Pb.data.predLog["v"])

# with 1/n and 2(p+1)/n horizontal lines:
# p+1 = 
length(Pb.data.lmN$coefficients)
length(Pb.data.logmodel$coefficients)
# ? î Stämmer detta? î

ggplot(cbind(Pb.data.predLog), aes(x = year0, y = v)) +
  geom_jitter(width = 1) +
  geom_hline(yintercept = 1/nrow(Pb.data)) +
  geom_hline(yintercept = 2*length(Pb.data.logmodel$coefficients)/nrow(Pb.data), 
             color = "red") +
  labs(title = "Leverage vs year") +
  labs(caption = "y = 1/n (black) and 2(p+1)/n (red)") +
  theme(text = element_text(size = 18))+
  expand_limits(y = 0)

ggplot(cbind(Pb.data.predL), aes(x = year0, y = v)) +
  geom_jitter(width = 1) +
  geom_hline(yintercept = 1/nrow(Pb.data)) +
  geom_hline(yintercept = 2*length(Pb.data.lmN$coefficients)/nrow(Pb.data), 
             color = "red") +
  labs(title = "Leverage vs year") +
  labs(caption = "y = 1/n (black) and 2(p+1)/n (red)") +
  theme(text = element_text(size = 18))+
  expand_limits(y = 0)

mean(Pb.data$year)

#Is there any difference in the leverage between the two models? Why/why not?
#       No. Leverage is distance from mean (x) value, models only differs in y
#       hence the leverage is the same
#Any years where the observations have a high leverage?
#       1975 (0) 
#Which year would the leverage be at its minimum?
#       1995 (20) ___WHY DOE?___

# 3.A(b)


Pb.data$region <- relevel(Pb.data$region, "Jamtland") #DUBBELKOLLA I MZQ
Pb.logregionmodel <- lm(logPb~year0 + region, data = 
                          Pb.data[c("year0", "logPb", "region")])

Pb.data.predRegion <- cbind(
  Pb.data, 
  fit = predict(Pb.logregionmodel),
  r = rstudent(Pb.logregionmodel))

# leverage
Pb.data.predRegion$v <- influence(Pb.logregionmodel)$hat

ggplot(cbind(Pb.data.predRegion), aes(x = year0, y = v, color = region)) +
  geom_jitter(width = 1) +
  geom_hline(yintercept = 1/nrow(Pb.data)) +
  geom_hline(yintercept = 2*length(Pb.logregionmodel$coefficients)/nrow(Pb.data), 
             color = "red") +
  labs(title = "Leverage vs year") +
  labs(caption = "y = 1/n (black) and 2(p+1)/n (red)") +
  theme(text = element_text(size = 18))+
  expand_limits(y = 0)

#Any patterns of large leverage? 
#   High values for early and late year, due to quadratic relation with distance 
#   from mean x
#
#Why are the regions ordered as they are? 
#   Fewer observations leads to larger leverage.


# 3.A(c)

# plot residuals####
ggplot(Pb.data.predRegion, aes(x = fit, y = r)) +
  geom_point(size = 3) +
  geom_hline(yintercept = c(-2, 0, 2)) +
  geom_hline(yintercept = c(-3, 3), linetype = 2) +
  geom_smooth() +
  labs(title = "Pb: residuals vs fitted values") +
  xlab("fitted values (log weight)") +
  ylab("studentized residuals") +
  theme(text = element_text(size = 18))

#Are there any trends in the residuals? 
#   Seem like a "quadratic" trend. Larger positive resudials for 
#   
#Are there any unpleasantly large residuals?
#   Yes, two large positive residuals.


# 3.A(d)
ggplot(Pb.data.predRegion, aes(x = fit, y = r)) +
  geom_point(size = 3) +
  geom_hline(yintercept = c(-2, 0, 2)) +
  geom_hline(yintercept = c(-3, 3), linetype = 2) +
  geom_smooth() +
  labs(title = "Pb: residuals vs fitted values") +
  xlab("fitted values (log weight)") +
  ylab("studentized residuals") +
  theme(text = element_text(size = 18))+
  facet_wrap(~region)

# Are there any trends in the residuals in any of the regions? 
#   
#   
# What might that indicate?
#   


# 3.A(e)

ggplot(Pb.data.predRegion, aes(x = fit, y = sqrt(abs(r)))) +
  geom_point(size = 3) +
  geom_hline(yintercept = c(sqrt(qnorm(0.75)), sqrt(2))) +
  geom_hline(yintercept = sqrt(3), linetype = 2) +
  geom_smooth() +
  labs(title = "Pike: constant variance?") +
  xlab("fitted values (log weight)") +
  ylab("sqrt(|r*|)") +
  theme(text = element_text(size = 18))+
  expand_limits(y = 0)+
  facet_wrap(~region)

# Are there any unpleasant trends in the residual variability in any of the regions?
#   

# 3.A(f)

# Cook's D####
Pb.data.predRegion$D <- cooks.distance(Pb.logregionmodel)
head(Pb.data.predRegion)  


# Plot against r*
(f1.Pb <- length(Pb.logregionmodel$coefficients))
(f2.Pb <- Pb.logregionmodel$df.residual)
(cook.limit.pike <- qf(0.5, f1.Pb, f2.Pb))
ggplot(Pb.data.predRegion, aes(fit, D)) + 
  geom_point(size = 3) +
  #geom_hline(yintercept = cook.limit.pike, color = "red") +
  geom_hline(yintercept = 4/nrow(Pb.data.predRegion), linetype = 2, 
                          color = "red") +
  xlab("Fitted values") +
  ylab("D_i") +
  labs(title = "Pike: Cook's D") +
  labs(caption = "4/n (dashed), F_0.5, p+1, n-(p+1) (solid)") +
  theme(text = element_text(size = 18))+
  facet_wrap(~region)

(Pb.data.predRegion.extrcook <- Pb.data.predRegion[
                                (Pb.data.predRegion$D) > 0.0075, ])

# Are there any observations that have had an substantially larger influence on 
# the estimates than the rest? 
#   Yes perticularly___ one (relatively) large for Vastra Gotaland
#
#Were they also observations with high leverage? 
#   Hard to tell....
#
# Were they also observations with large residuals?
#   Yes, same as first question

# 3.A(g)

# DFBETAS####
head(dfbetas(Pb.logregionmodel))
Pb.data.predRegion$df0 <- dfbetas(Pb.logregionmodel)[, "(Intercept)"]
Pb.data.predRegion$df1 <- dfbetas(Pb.logregionmodel)[, "year0"]
head(Pb.data.predRegion)

# 3.A(g)

# DFBETAS####
head(dfbetas(Pb.logregionmodel))
Pb.data.predRegion$df0 <- dfbetas(Pb.logregionmodel)[, "(Intercept)"]
Pb.data.predRegion$df1 <- dfbetas(Pb.logregionmodel)[, "year0"]


#dfbetas for beta_0:
ggplot(Pb.data.predRegion, aes(x = year0, y = df0)) +
  geom_point(size = 2) +
  geom_hline(yintercept = 0) +
  ylab("DFBETAS_0(i)") +
  xlab("Fitted values") +
  labs(title = "Pike: DFBETAS_0: impact on the intercept",
       subtitle = "without the strange fish") +
  labs(caption = "y = sqrt(F_0.5) and 2/sqrt(n)") +
  theme(text = element_text(size = 18))+
  facet_wrap(~region)


# 3.A(h)
Pb.data["logPb"] = log(Pb.data["Pb"])
ggplot(data = Pb.data, aes(x = year, y = logPb)) +
  geom_point() +
  geom_point(data=Pb.data, 
             aes(x=2010, y=2.995732), 
             color='red',
             size=3)


# 3.B(a) ####

(Pb.year_regionModel <- lm(logPb~year0*region, 
                           data = Pb.data[c("year0", "region", "logPb")]))

(anova(Pb.logregionmodel))
(anova(Pb.year_regionModel))
(Pb.anova <- anova(Pb.logregionmodel, Pb.year_regionModel))


Pb.data.predYearRegion <- cbind(
  Pb.data, 
  fit = predict(Pb.year_regionModel),
  r = rstudent(Pb.year_regionModel))

ggplot(Pb.data.predYearRegion, aes(x = fit, y = r)) +
  geom_point(size = 3) +
  geom_hline(yintercept = c(-2, 0, 2)) +
  geom_hline(yintercept = c(-3, 3), linetype = 2) +
  geom_smooth() +
  labs(title = "Pb: residuals vs fitted values") +
  xlab("fitted values (log weight)") +
  ylab("studentized residuals") +
  theme(text = element_text(size = 18))+
  facet_wrap(~region)


# Significant improvement?

# Is the rate of decline the same in all locations? 

# Also redo the residual plot in 3.A(d). Has anything happened to the trends?


# 3.B(b) #

(Pb.year_region.sum <- summary(Pb.year_regionModel))
# R-sqr = 0.8129, adj-R-sqr = 0.8115
(Pb.year_regionModel.bic <- BIC(Pb.year_regionModel)) # 1415.769
(Pb.year_regionModel.Aic <- AIC(Pb.year_regionModel)) # 1359.497

(Pb.region.sum <- summary(Pb.logregionmodel))
# R-sqr = 0.81, adj-R-sqr = 0.8092
(Pb.logregionmodel.bic <- BIC(Pb.logregionmodel)) # 1406.083
(Pb.logregionmodel.aic <- AIC(Pb.logregionmodel)) # 1370.274

(Pb.year.sum <- summary(Pb.data.logmodel))
# R-sqr = 0.6544, adj-R-sqr = 0.6541 
(Pb.logregionmodel.bic <- BIC(Pb.data.logmodel)) # 2114.118
(Pb.logregionmodel.aic <- AIC(Pb.data.logmodel)) # 2098.771

# Do the measures agree on which model is best? Worst?

# For the model that is best according to AIC, how much of the variability 
# in log-lead concentration does is explain?
  









