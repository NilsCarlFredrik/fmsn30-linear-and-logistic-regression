############# Part 5 of project 2 ############
library(ggplot2)
# This library is for calculating ROC-curves, AUC and
# confidence interval for AUc:
library(pROC)
# Hosmer-Lemeshow goodness of fit test:
library(ResourceSelection)

load('Data/weather.rda')
weather$lowrain <- as.numeric(weather$rain < 25)


head(weather)

# Create models
(model.2b <- glm(lowrain ~ temp, family="binomial", data=weather))
(model.3a <- glm(lowrain ~ I(pressure-1012), family="binomial", data=weather))
(model.4a <- glm(lowrain ~ temp + I(pressure-1012) + temp*I(pressure-1012) + location, family="binomial", data=weather))

# Predict phat
pred.phat <- cbind(
  weather,
  p.2b = predict(model.2b, type = "response"),
  p.3a = predict(model.3a, type = "response"),
  p.4a = predict(model.4a, type = "response"))
head(pred.phat)

# Classify Yhat
pred.phat$yhat.2b <- as.numeric(pred.phat$p.2b > 0.5)
pred.phat$yhat.3a <- as.numeric(pred.phat$p.3a > 0.5)
pred.phat$yhat.4a <- as.numeric(pred.phat$p.4a > 0.5)
head(pred.phat)

(row.01 <- table(weather$lowrain))

# Confusion matrix
(col.01.2b <- table(pred.phat$yhat.2b))
(confusion.2b <- table(pred.phat$lowrain, pred.phat$yhat.2b))
(spec.2b <- confusion.2b[1, 1] / row.01[1])
(sens.2b <- confusion.2b[2, 2] / row.01[2])
(accu.2b <- sum(diag(confusion.2b)) / sum(confusion.2b))
(prec.2b <- confusion.2b[2, 2] / col.01.2b[2])

(col.01.3a <- table(pred.phat$yhat.3a))
(confusion.3a <- table(pred.phat$lowrain, pred.phat$yhat.3a))
(spec.3a <- confusion.3a[1, 1] / row.01[1])
(sens.3a <- confusion.3a[2, 2] / row.01[2])
(accu.3a <- sum(diag(confusion.3a)) / sum(confusion.3a))
(prec.3a <- confusion.3a[2, 2] / col.01.3a[2])

(col.01.4a <- table(pred.phat$yhat.4a))
(confusion.4a <- table(pred.phat$lowrain, pred.phat$yhat.4a))
(spec.4a <- confusion.4a[1, 1] / row.01[1])
(sens.4a <- confusion.4a[2, 2] / row.01[2])
(accu.4a <- sum(diag(confusion.4a)) / sum(confusion.4a))
(prec.4a <- confusion.4a[2, 2] / col.01.4a[2])


# ROC
(roc.2b <- roc(lowrain ~ p.2b, data = pred.phat))
# save the coordinates in a data frame for plotting.
roc.df.2b <- coords(roc.2b, transpose = FALSE)
roc.df.2b$model <- "2b"
head(roc.df.2b)

# Ideal model
roc.df.ideal <- data.frame(sensitivity = c(0, 1, 1),
                           specificity = c(1, 1, 0),
                           threshold = c(NA, NA, NA))
roc.df.ideal$model <- "ideal"

# ROC-curves for all models####
roc.2b <- roc(lowrain ~ p.2b, data = pred.phat)
roc.df.2b <- coords(roc.2b, transpose = FALSE)
roc.df.2b$model <- "2b"
roc.3a <- roc(lowrain ~ p.3a, data = pred.phat)
roc.df.3a <- coords(roc.3a, transpose = FALSE)
roc.df.3a$model <- "3a"
roc.4a <- roc(lowrain ~ p.4a, data = pred.phat)
roc.df.4a <- coords(roc.4a, transpose = FALSE)
roc.df.4a$model <- "4a"

roc.df <- rbind(roc.df.2b, roc.df.3a, roc.df.4a)

# Plot all ROC-curves with different color
ggplot(roc.df, aes(specificity, sensitivity,
                   color = model)) +
  geom_path(size = 1) +
  coord_fixed() +       # square plotting area
  scale_x_reverse() +   # Reverse scale on the x-axis!
  labs(title = "ROC-curves for all the models") +
  theme(text = element_text(size = 14))

#Collect AUC and intervals for all the models:
(aucs <- 
    data.frame(
      model = c("2b", "3a", "4a"),
      auc = c(auc(roc.2b), auc(roc.3a), auc(roc.4a)),
      lwr = c(ci(roc.2b)[1], ci(roc.3a)[1],
              ci(roc.4a)[1]),
      upr = c(ci(roc.2b)[3], ci(roc.3a)[3],
              ci(roc.4a)[3])))

# Compare the AUC for the models:
roc.test(roc.2b, roc.3a)

# experiment with different values of "limit" to find the
# optimal combination of sens and spec.
# model 2b
limit.2b <- 0.601
roc.df.2b[roc.df.2b$sensitivity > limit.2b & 
           roc.df.2b$specificity > limit.2b, ]
I_max.2b <- which(roc.df.2b$sensitivity > limit.2b & 
                   roc.df.2b$specificity > limit.2b)
threshold.2b = roc.df.2b$threshold[I_max.2b]
## 3a
limit.3a <- 0.655
roc.df.3a[roc.df.3a$sensitivity > limit.3a & 
            roc.df.3a$specificity > limit.3a, ]
I_max.3a <- which(roc.df.3a$sensitivity > limit.3a & 
                    roc.df.3a$specificity > limit.3a)
threshold.3a = roc.df.3a$threshold[I_max.3a]
## 4a
limit.4a <- 0.732
roc.df.4a[roc.df.4a$sensitivity > limit.4a & 
            roc.df.4a$specificity > limit.4a, ]
I_max.4a <- which(roc.df.4a$sensitivity > limit.4a & 
                    roc.df.4a$specificity > limit.4a)
threshold.4a = roc.df.4a$threshold[I_max.4a]

ggplot(roc.df, aes(specificity, sensitivity)) +
  geom_path(aes(color = threshold), size = 2) +
  geom_point(data = roc.df.2b[I_max.2b, ], color = "black", size = 3) +
  geom_point(data = roc.df.3a[I_max.3a, ], color = "black", size = 3) +
  geom_point(data = roc.df.4a[I_max.4a, ], color = "black", size = 3) +
  #  geom_abline(intercept = 1, slope = 1, linetype = "dashed") +
  scale_color_gradientn(colours = rainbow(5)) +
  coord_fixed() +       # square plotting area
  scale_x_reverse() +   # Reverse scale on the x-axis!
  labs(title = "ROC-curve for all models",
       caption = "Black dot = optimal threshold") +
  facet_wrap(~ model)


# Classify Yhat again with new thresholds
pred.phat$yhat.2b <- as.numeric(pred.phat$p.2b > threshold.2b)
pred.phat$yhat.3a <- as.numeric(pred.phat$p.3a > threshold.3a)
pred.phat$yhat.4a <- as.numeric(pred.phat$p.4a > threshold.4a)
head(pred.phat)

(row.01 <- table(weather$lowrain))

# Confusion matrix with new thresholds
(col.01.2b <- table(pred.phat$yhat.2b))
(confusion.2b <- table(pred.phat$lowrain, pred.phat$yhat.2b))
(spec.2b <- confusion.2b[1, 1] / row.01[1])
(sens.2b <- confusion.2b[2, 2] / row.01[2])
(accu.2b <- sum(diag(confusion.2b)) / sum(confusion.2b))
(prec.2b <- confusion.2b[2, 2] / col.01.2b[2])

(col.01.3a <- table(pred.phat$yhat.3a))
(confusion.3a <- table(pred.phat$lowrain, pred.phat$yhat.3a))
(spec.3a <- confusion.3a[1, 1] / row.01[1])
(sens.3a <- confusion.3a[2, 2] / row.01[2])
(accu.3a <- sum(diag(confusion.3a)) / sum(confusion.3a))
(prec.3a <- confusion.3a[2, 2] / col.01.3a[2])

(col.01.4a <- table(pred.phat$yhat.4a))
(confusion.4a <- table(pred.phat$lowrain, pred.phat$yhat.4a))
(spec.4a <- confusion.4a[1, 1] / row.01[1])
(sens.4a <- confusion.4a[2, 2] / row.01[2])
(accu.4a <- sum(diag(confusion.4a)) / sum(confusion.4a))
(prec.4a <- confusion.4a[2, 2] / col.01.4a[2])


######################### Hosmer-Lemeshow tests #########################

################# 2b ####################

# hoslem 2b ---------------------------------------------------------------


#plot in sorted p-order
# order(variable) gives the ranks for the values in variable.
# It can then be used to sort the data frame:
pred.sort.2b <- pred.phat[order(pred.phat$p.2b), ]
pred.sort.2b$rank <- seq(1, nrow(pred.sort.2b))
head(pred.sort.2b)

# Divide the n=500 observations into g=10 groups:
n <- nrow(pred.sort.2b)
g <- 9
# with ng = 50 observations each:
ng <- n/g

# Plot p_i and Y_i
# Add i vertical jitter to Y_i to separate them
ggplot(pred.sort.2b, aes(rank, p.2b)) +
  geom_point() +
  geom_jitter(aes(y = lowrain), height = 0.01) +
  geom_vline(xintercept = seq(ng, nrow(pred.sort.2b) - ng, ng)) +
  labs(title = "Model 3: Estimated probabilities by increasing size",
       caption = "g = 10 groups",
       x = "(i) = 1,...,n", y = "p-hat") +
  theme(text = element_text(size = 14))


# A for-loop to set the group numbers:
pred.sort.2b$group <- NA
for (k in seq(1, g)) {
  I <- (k - 1)*ng + seq(1, ng)
  pred.sort.2b$group[I] <- k
}
head(pred.sort.2b)

# Number of successes:
OE1 <- merge(aggregate(lowrain ~ group, data = pred.sort.2b, FUN = sum),
             aggregate(p.2b ~ group, data = pred.sort.2b, FUN = sum))
OE1
# Number of failures = n_g - successes:
OE0 <- OE1
OE0$lowrain <- ng - OE1$lowrain
OE0$p.2b <- ng - OE1$p.2b
# A variable to cure for color coding:
OE1$outcome <- "O1k, E1k"
OE0$outcome <- "O0k, E0k"
# Bind the two data sets as rows (r):
(OE <- rbind(OE1, OE0))

# And plot
ggplot(OE, aes(group, p.2b, color = outcome)) +
  geom_line(size = 1) +
  geom_line(aes(y = lowrain), linetype = "dashed", size = 1) +
  labs(title = "Model 2b: Observed and expected in each group",
       caption = "solid = expected, dashed = observed",
       y = "number of observations") +
  theme(text = element_text(size = 14)) +
  scale_x_continuous(breaks = seq(1, g))

# The test:
(chi2HL <- sum((OE$lowrain - OE$p.2b)^2/OE$p.2b))
# chi2-quantile to compare with:
qchisq(1 - 0.05, g - 2)
# or P-value:
pchisq(chi2HL, g - 2, lower.tail = FALSE)

############### 3a ##################

# hoslem 3a ---------------------------------------------------------------

(HL.3a <- hoslem.test(pred.sort.3a$lowrain, pred.sort.3a$p.3a,
                     g = 4))

#plot in sorted p-order
# order(variable) gives the ranks for the values in variable.
# It can then be used to sort the data frame:
pred.sort.3a <- pred.phat[order(pred.phat$p.3a), ]
pred.sort.3a$rank <- seq(1, nrow(pred.sort.3a))
head(pred.sort.3a)

# Divide the n=500 observations into g=10 groups:
n <- nrow(pred.sort.3a)
g <- 4
# with ng = 50 observations each:
ng <- n/g

# Plot p_i and Y_i
# Add i vertical jitter to Y_i to separate them
ggplot(pred.sort.3a, aes(rank, p.3a)) +
  geom_point() +
  geom_jitter(aes(y = lowrain), height = 0.01) +
  geom_vline(xintercept = seq(ng, nrow(pred.sort.3a) - ng, ng)) +
  labs(title = "Model 3a: Estimated probabilities by increasing size",
       caption = "g = 10 groups",
       x = "(i) = 1,...,n", y = "p-hat") +
  theme(text = element_text(size = 14))

# A for-loop to set the group numbers:
pred.sort.3a$group <- NA
for (k in seq(1, g)) {
  I <- (k - 1)*ng + seq(1, ng)
  pred.sort.3a$group[I] <- k
}
head(pred.sort.3a)

(HL.3a <- hoslem.test(pred.sort$lowrain, pred.sort$p.3a, 
                      g = 4))

# Number of successes:
OE1 <- merge(aggregate(lowrain ~ group, data = pred.sort.3a, FUN = sum),
             aggregate(p.3a ~ group, data = pred.sort.3a, FUN = sum))
OE1
# Number of failures = n_g - successes:
OE0 <- OE1
OE0$lowrain <- ng - OE1$lowrain
OE0$p.3a <- ng - OE1$p.3a
# A variable to cure for color coding:
OE1$outcome <- "O1k, E1k"
OE0$outcome <- "O0k, E0k"
# Bind the two data sets as rows (r):
(OE <- rbind(OE1, OE0))

# Set the tickmarks on the x-axis to integers 1,...,g
ggplot(OE, aes(group, p.3a, color = outcome)) +
  geom_line(size = 1) +
  geom_line(aes(y = lowrain), linetype = "dashed", size = 1) +
  labs(title = "Model 3a: Observed and expected in each group",
       caption = "solid = expected, dashed = observed",
       y = "number of observations") +
  theme(text = element_text(size = 14)) +
  scale_x_continuous(breaks = seq(1, g))

# The test:
(chi2HL <- sum((OE$lowrain - OE$p.3a)^2/OE$p.3a))
# chi2-quantile to compare with:
qchisq(1 - 0.05, g - 2)
# or P-value:
pchisq(chi2HL, g - 2, lower.tail = FALSE)

############### 4a ##################

# hoslem 4a ---------------------------------------------------------------


#plot in sorted p-order
# order(variable) gives the ranks for the values in variable.
# It can then be used to sort the data frame:
pred.sort.4a <- pred.phat[order(pred.phat$p.4a), ]
pred.sort.4a$rank <- seq(1, nrow(pred.sort.4a))
head(pred.sort.4a)

# Divide the n=500 observations into g=10 groups:
n <- nrow(pred.sort.4a)
g <- 11
# with ng = 50 observations each:
ng <- n/g

# Plot p_i and Y_i
# Add i vertical jitter to Y_i to separate them
ggplot(pred.sort.4a, aes(rank, p.4a)) +
  geom_point() +
  geom_jitter(aes(y = lowrain), height = 0.01) +
  geom_vline(xintercept = seq(ng, nrow(pred.sort.4a) - ng, ng)) +
  labs(title = "Model 3: Estimated probabilities by increasing size",
       caption = "g = 10 groups",
       x = "(i) = 1,...,n", y = "p-hat") +
  theme(text = element_text(size = 14))


# A for-loop to set the group numbers:
pred.sort.4a$group <- NA
for (k in seq(1, g)) {
  I <- (k - 1)*ng + seq(1, ng)
  pred.sort.4a$group[I] <- k
}
head(pred.sort.4a)

# Number of successes:
OE1 <- merge(aggregate(lowrain ~ group, data = pred.sort.4a, FUN = sum),
             aggregate(p.4a ~ group, data = pred.sort.4a, FUN = sum))
OE1
# Number of failures = n_g - successes:
OE0 <- OE1
OE0$lowrain <- ng - OE1$lowrain
OE0$p.4a <- ng - OE1$p.4a
# A variable to cure for color coding:
OE1$outcome <- "O1k, E1k"
OE0$outcome <- "O0k, E0k"
# Bind the two data sets as rows (r):
(OE <- rbind(OE1, OE0))

# And plot:
# Set the tickmarks on the x-axis to integers 1,...,g
ggplot(OE, aes(group, p.4a, color = outcome)) +
  geom_line(size = 1) +
  geom_line(aes(y = lowrain), linetype = "dashed", size = 1) +
  labs(title = "Model 4a: Observed and expected in each group",
       caption = "solid = expected, dashed = observed",
       y = "number of observations") +
  theme(text = element_text(size = 14)) +
  scale_x_continuous(breaks = seq(1, g))

# The test:
(chi2HL <- sum((OE$lowrain - OE$p.4a)^2/OE$p.4a))
# chi2-quantile to compare with:
qchisq(1 - 0.05, g - 2)
# or P-value:
pchisq(chi2HL, g - 2, lower.tail = FALSE)

