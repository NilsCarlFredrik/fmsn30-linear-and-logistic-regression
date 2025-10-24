# Lecture 7: Example 1,
# Introductory example, 26/4-21:
# Probability, odds, logodds

library(ggplot2)

# Introductory example####
load("Data/exampledata.rda")
head(exampledata)

# plot log-odds against x####
ggplot(exampledata, aes(x, logodds, color = model)) +
  geom_line(aes(linetype = model), size = 1.5) +
  labs(title = "log-odds as a function of x",
       color = "log-odds", linetype = "log-odds") +
  xlab("x") + ylab("log-odds = ln p/(1-p)") +
  theme(text = element_text(size = 18))

# plot odds against x####
# Note: lims() cuts the y-axis at 21 (giving warning
# messages for points left out of the plot).
# Try plotting without it and see what happens.

ggplot(exampledata, aes(x, odds, color = model)) +
  geom_line(aes(linetype = model), size = 1.5) +
  labs(title = "odds as a function of x",
       color = "log-odds", linetype = "log-odds") +
  lims(y = c(0, 21)) +
  xlab("x") + ylab("odds = p/(1-p) (odds < 20)") +
  theme(text = element_text(size = 18))

# plot p against x####
ggplot(exampledata, aes(x, p, color = model)) +
  geom_line(aes(linetype = model), size = 1.5) +
  labs(title = "Pr(Y = 1) as a function of x",
       color = "log-odds", linetype = "log-odds") +
  xlab("x") + ylab("p") +
  theme(text = element_text(size = 18))
