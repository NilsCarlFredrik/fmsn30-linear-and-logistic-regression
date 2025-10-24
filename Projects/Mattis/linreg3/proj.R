load('data/fhm_data.RData')

library(ggplot2)

ggplot(fhm.data, aes(day_nbr_region, log(new_cases)))+
  geom_point()+
  geom_smooth(method="lm")+
  facet_wrap(~region)

model.poly <- lm(fhm.data$new_cases ~ poly(fhm.data$day_nbr_region,3)*fhm.data$region)
  
summary(model.poly)

pred.all = predict(model.poly)

ggplot(fhm.data, aes(day_nbr_region, new_cases))+
  geom_point()+
  geom_line(aes(y = pred.all), size=1, color='red')+
  facet_wrap(~region)

sthlm.data <- fhm.data[which(fhm.data$region == "Stockholm"),]

model.poly.sthlm <- lm(new_cases ~ poly(day_nbr_region,5), sthlm.data)

pred.sthlm <- predict(model.poly.sthlm)
conf.sthlm <- predict(model.poly.sthlm, interval = "confidence")

sthlm.data.lm <- cbind(sthlm.data,conf.sthlm)

ggplot(sthlm.data.lm, aes(obs_date, new_cases))+
  geom_point()+
  geom_ribbon( aes(ymin = lwr, ymax = upr, color = NULL), alpha = .15)+
  geom_line(aes(y=fit), size=1, color="red")

d <- 1:20
AIC_val <- NULL
BIC_val <- NULL
model.poly.sthlm <- NULL

for (val in d){
  model.poly.sthlm <- lm(new_cases ~ poly(day_nbr_region,val), sthlm.data)
  AIC_val[val] <- AIC(model.poly.sthlm)
  BIC_val[val] <- BIC(model.poly.sthlm)
  
}

model.poly.sthlm10 <- lm(new_cases ~ poly(day_nbr_region,10), sthlm.data)

pred.sthlm1 = predict(model.poly.sthlm1)
pred.sthlm2 = predict(model.poly.sthlm2)
pred.sthlm3 = predict(model.poly.sthlm3)
pred.sthlm4 = predict(model.poly.sthlm4)
pred.sthlm5 = predict(model.poly.sthlm5)
pred.sthlm6 = predict(model.poly.sthlm6)
pred.sthlm7 = predict(model.poly.sthlm7)
pred.sthlm8 = predict(model.poly.sthlm8)
pred.sthlm9 = predict(model.poly.sthlm9)
pred.sthlm10 = predict(model.poly.sthlm10)

ggplot(sthlm.data, aes(day_nbr_region, new_cases))+
  geom_point()+
  geom_line(aes(y = pred.sthlm1), size=1,color=)+
  geom_line(aes(y = pred.sthlm2), size=1)+
  geom_line(aes(y = pred.sthlm3), size=1)+
  geom_line(aes(y = pred.sthlm4), size=1)+
  geom_line(aes(y = pred.sthlm5), size=1)+
  geom_line(aes(y = pred.sthlm6), size=1)+
  geom_line(aes(y = pred.sthlm7), size=1)+
  geom_line(aes(y = pred.sthlm8), size=1)+
  geom_line(aes(y = pred.sthlm9), size=1)+
  geom_line(aes(y = pred.sthlm10), size=1)


ggplot(poly.df, aes(d, BIC_val))+
  geom_point()

model.data <- cbind(d,AIC_val,BIC_val)
poly.df = data.frame(d,AIC_val,BIC_val)

ggplot(poly.df, aes(d, AIC_val))+
  geom_point()


model.poly.sthlm <- lm(new_cases ~ poly(day_nbr_region,3), sthlm.data)

pred.sthlm = predict(model.poly.sthlm)

ggplot(sthlm.data, aes(day_nbr_region, new_cases))+
  geom_point()+
  geom_line(aes(y = pred.sthlm), size=1, color='red')

summary(model.poly.sthlm)

student_resid = rstudent(model.poly.sthlm)

ggplot(sthlm.data, aes(pred.sthlm, student_resid))+
  geom_point()

library(MASS)
model.glm <- glm.nb(new_cases ~ poly(day_nbr_region,7), sthlm.data)

summary(model.glm)

pred.sthlm.glm = predict(model.glm, type="response")

ggplot(sthlm.data, aes(day_nbr_region, new_cases))+
  geom_point()+
  geom_line(aes(y = pred.sthlm.glm), size=1, color='red')

AIC_val.glm <- NULL
BIC_val.glm <- NULL
model.poly.sthlm.glm <- NULL

for (val in d){
  model.poly.sthlm.glm <- glm.nb(new_cases ~ poly(day_nbr_region,val), sthlm.data)
  AIC_val.glm[val] <- AIC(model.poly.sthlm.glm)
  BIC_val.glm[val] <- BIC(model.poly.sthlm.glm)
  
}



model.data.glm <- cbind(d,AIC_val.glm,BIC_val.glm)



