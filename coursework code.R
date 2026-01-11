load("~/Documents/RStudio Folder/csdur.Rda")
install.packages("languageR")
install.packages("tidyverse")
library(tidyverse)
library(languageR)
library(ggplot2)
#Load packages

view(csdur)
?as_tibble
csdur <- as_tibble(csdur)
csdur
#csdur is the table we will be using.

summary(csdur)

csdur %>%
  filter(sex == "f") %>%
  summarise(mean(age))
#Mean age of female

csdur %>%
  filter(sex == "m") %>%
  summarise(mean(age))
#Mean age of male

csdur %>%
  filter(sex == "f") %>%
  summarise(median(age))
#Median age of female

csdur %>%
  filter(condition == 'NB') %>%
  summarise(mean(mean_word_duration))
#Mean of mean_word_duration for NB (condition)

csdur %>%
  filter(condition == 'NB') %>%
  summarise(mean(mean_word_duration))

csdur %>%
  filter(condition == 'VOC') %>%
  summarise(mean(mean_word_duration))
#Mean of mean_word_duration for VOC (condition)

csdur %>%
  filter(condition == 'BAB') %>%
  summarise(mean(mean_word_duration))
#Mean of mean_word_duration for BAB (condition)

csdur %>%
  filter(condition == 'NB') %>%
  summarise(median(mean_word_duration))
#Median of mean_word_duration for NB

csdur %>%
  filter(condition == 'VOC') %>%
  summarise(median(mean_word_duration))
#Median of mean_word_duration for VOC

csdur %>%
  filter(condition == 'BAB') %>%
  summarise(median(mean_word_duration))
#Median of mean_word_duration for VOC

csdur %>%
  filter(condition == 'BAB' & sex == 'f' ) %>%
  summarise(median(mean_word_duration))
#Median of mean_word_duration for BAB in females

csdur %>%
  filter(condition == 'VOC' & sex == 'f' ) %>%
  summarise(median(mean_word_duration))
#Median of mean_word_duration for VOC in females

csdur %>%
  filter(condition == 'NB' & sex == 'f' ) %>%
  summarise(median(mean_word_duration))
#Median of mean_word_duration for NB in females

csdur %>%
  filter(condition == 'NB' & sex == 'f' ) %>%
  summarise(mean(mean_word_duration))
#Mean of mean_word_duration for NB in females

csdur %>%
  filter(condition == 'VOC' & sex == 'f' ) %>%
  summarise(mean(mean_word_duration))
#Mean of meean_word_duration for VOC in females

csdur %>%
  filter(condition == 'BAB' & sex == 'f' ) %>%
  summarise(mean(mean_word_duration))
#Mean of mean_word_duration for BAB in females

csdur %>%
  filter(condition == 'BAB' & sex == 'm' ) %>%
  summarise(median(mean_word_duration))
#Median of mean_word_duration for BAB in males

csdur %>%
  filter(condition == 'VOC' & sex == 'm' ) %>%
  summarise(median(mean_word_duration))
#Median of mean_word_duration for VOC in males

csdur %>%
  filter(condition == 'NB' & sex == 'm' ) %>%
  summarise(median(mean_word_duration))
#Median of mean_word_duration for NB in males

csdur %>%
  filter(condition == 'BAB' & sex == 'm' ) %>%
  summarise(mean(mean_word_duration))
#Mean of mean_word_duration for BAB in males

csdur %>%
  filter(condition == 'VOC' & sex == 'm' ) %>%
  summarise(mean(mean_word_duration))
#Mean of mean_word_duration for VOC in males

csdur %>%
  filter(condition == 'NB' & sex == 'm' ) %>%
  summarise(mean(mean_word_duration))
#Mean of mean_word_duration for NB in males

csdur %>%
  filter(sex == "m") %>%
  summarise(median_age = median(age))
#Median age of male
#(end of summary statistics)


#beginning of plots and graphs
plot(csdur$age, csdur$mean_word_duration)
#scatterplot age against mean word duration

plot(csdur$condition, csdur$mean_word_duration)
#boxplot of condition against mean word duration

ggplot(csdur, aes(condition, mean_word_duration))+
  geom_boxplot()+
  labs( x = "Condition", y = "Mean Word Duration (s)")
#boxplot of condition against mean duration (with labels, select all)

ggplot(csdur, aes(age, mean_word_duration)) +
  geom_point()+
  labs( x = "Age", y = "Mean Word Duration (s)")+
  geom_smooth(method = 'lm')
#scatterplot of age against mean word duration (to visualise negative correlation)

hist(csdur$age)
#histogram

csdur%>%
  filter(condition == "NB")%>%
  ggplot(aes(age, mean_word_duration))+
  geom_point()+
  labs(x = "Age", y = "Mean Word Duration (s)")+
  geom_smooth(method = "lm")
#scatter-plot of age (x) and mean word duration (y) when condition is NB

csdur%>%
  filter(condition == "VOC") %>%
  ggplot(aes(age, mean_word_duration))+
  geom_point()+
  labs(x = "Age", y = "Mean Word Duration (s)")+
  geom_smooth(method = "lm")
#scatter-plot of age (x) and mean word duration (y) when condition is VOC

csdur %>%
  filter(condition == "BAB") %>%
  ggplot(aes(age, mean_word_duration)) +
  geom_point() +
  labs(x = "Age", y = "Mean Word Duration (s)") +
  geom_smooth(method = "lm")
#scatter-plot of age (x) and mean word duration (y) when condition is BAB

csdur %>%
  ggplot()+
  aes(age, mean_word_duration, colour = condition)+
  geom_point()+
  stat_smooth(method = "lm")+
  facet_wrap(~condition)+
  labs(x = 'Age', y = 'Mean Word Duration (s)')
#regression model predicting Mean Word Duration in colour

cor(csdur$mean_word_duration, csdur$age)
#Pearson's R is -0.2604056 , as mean_word_duration decreases, age increases (reflected by negative correlation)


lm(csdur$mean_word_duration ~ csdur$age + csdur$condition, data = csdur)
#simpler model
  
summary(lm(csdur$mean_word_duration ~ csdur$age + csdur$condition, data = csdur))
#simpler model summary

sd(csdur$mean_word_duration)
#standard deviation


csdur %>%
  group_by(condition) %>%
  summarise(sd(mean_word_duration))
#standard deviation of mean word duration for each condition (NB, BAB, VOC)

sd(csdur$age)


cor(csdur$age, csdur$mean_word_duration, method = "pearson")
#not sure if necessary to include

#mean word duration: 0.43 – (0.01*age) + (0.02*BAB) + (0.1*VOC)
#NB is intercept when age is 0

csdur%>%
  ggplot()+
  aes(y = mean_word_duration, x = age)+
  geom_point()+
  geom_abline(aes(intercept = 0.43, slope = -0.01))+
  labs(y = "Mean Word Duration (s)", x = "Age")


#(multi)collinearity testing from this point onward
view(csdur)
plot(csdur)

summary(csdur)

mod1 <- lm(mean_word_duration ~ age + condition, data = csdur)
summary(mod1)
#R-squared value is 0.4026, adjusted for multiple predictors is 0.3961
#age coefficient = -0.01090
#p-value: <2.2e016 (***)


vif(csdur)

lm(csdur$mean_word_duration ~ csdur$age + csdur$condition, data = csdur)
#Intercept (NB) = 0.42680


#age = 0.01090
#conditionBAB = 0.0210
#conditionVOC = 0.9623

summary(lm(csdur$mean_word_duration ~ csdur$age + csdur$condition, data = csdur))
#Residual standard error: 0.05647 on 275 degrees of freedom
#Multiple R-squared: 0.4026 
#Adjusted R-squared for multiple predictors: 0.3961
#F-statistics: 61.78 on 3 and 275 DF, p-value: <2.2e-16 or <0.00

summary(csdur)

plot(csdur)

plot(csdur$condition, csdur$mean_word_duration)

fit<- lm(mean_word_duration ~ condition, data = csdur)

summary(fit)

fit2 <- csdur%>%
  mutate(binary_phrase = ifelse(condition == 'NB', 0, 1))

binarymodel <- csdur%>%
  mutate(conditionBAB = ifelse(condition == "BAB", 1, 0), conditionVOC = ifelse(condition == "VOC", 1, 0))

binarymodel

view(binarymodel)

binarymodel



lm(mean_word_duration ~ age + condition, data = csdur)

summary(lm(mean_word_duration ~ age + condition, data = csdur))

vif(lm(mean_word_duration ~ age + condition, data = csdur))


hist(fitbinarymodel$residuals)

qqnorm(fitbinarymodel$residuals)
qqline(fitbinarymodel$residuals)

plot(resid(fitbinarymodel))
plot(fitbinarymodel$fitted.values, fitbinarymodel$residuals)

vif(fitbinarymodel)



lm(mean_word_duration ~ age + condition, data = csdur)

lm(mean_word_duration ~ age * condition, data = csdur)
#more complex - must revert to simpler as there is no interaction between condition and age.

view(csdur)

csdur$condition <- relevel(csdur$condition, ref = "NB")
#NB intercept

lm(mean_word_duration ~ age + condition, data = csdur)

vif(lm(mean_word_duration ~ age + condition, data = csdur))

summary(csdur)

mod1 = lm(mean_word_duration ~ age + condition, data = csdur)
#linear regression model that captures both age and condition as effects

summary(mod1)
vif(mod1)

qqnorm(resid(mod1))
qqline(resid(mod1))

plot(resid(mod1))

hist(mod1$residuals)

plot(mod1$fitted.values, mod1$residuals)

csdur %>%
  ggplot()+
  aes(age, mean_word_duration, colour = condition)+
  geom_point()+
  stat_smooth(method = "lm")+
  facet_wrap(~condition)
#regression model predicting Mean Word Duration in colour

csdur%>%
  ggplot()+
  aes(age, mean_word_duration, colour = condition)+
  geom_point()+
  stat_smooth(method='lm')+
  labs(x = "Age", y = "Mean Word Duration (s)")

ggplot(csdur, aes(x = age, y = mean_word_duration)) +
  geom_point()+
  labs( x = "Age", y = "Mean Word Duration")+
  geom_smooth(method = 'lm')
#create scatter-plot of age (x) and mean word duration (y)


#MOD2 is the more complicated model, but would only be relevant if there was an interaction between AGE and CONDITION.
#because there is no interaction between age and condition (see VIF(mod1)), this section is virtually pointless. 
#however it remains nonetheless to show WHY we have decided to revert to the simpler model.
mod2 = lm(mean_word_duration ~ age + condition + condition:age, data = csdur)
summary(mod2)
#mod 2 summary                              #Estimate  Std. Error  t value    Pr(>|t|)    
#NB (no barrier)  when age is 0            -0.007451   0.003360     -2.218    0.02739 * 
#multiple r-squared for mod 2 = 0.4064.     adjusted R-squared: 0.3955 (for mod2)
qqnorm(resid(mod2))
qqline(resid(mod2))
#right skew in this particular mode, so residuals are not completely normally distributed.
#normality assumption is partially violated, must be careful with accepting conclusions

hist(resid(mod2))

plot(resid(mod2))
#random distribution, seemingly homoscedastic??


#load car package for colinearity
library(car)

vif(mod2)



