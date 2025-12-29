library(tidyverse)
library(ggplot2)
library(readxl)

#1.To read data set

OSE <-  read_excel("dataset_new.xlsx")

attach(OSE)


#2.Check for missing values in the entire data set
missing_data <- sum(is.na(OSE))
print(paste("Total missing data:", missing_data))

#3. Check for missing values in specific columns
missing_per_column <- data.frame(colSums(is.na(OSE)))
print(missing_per_column)

#4.check null values in the data set
null_data <- sum(is.null(OSE))
print(paste("Total null data:", null_data))

Tf = OSE$Tf
Hf = OSE$Hf
Tin= OSE$Tin
Tout = OSE$Tout
Rain = OSE$Rain
GreenLeafInputAmount = OSE$GreenLeafInputAmount
GreenLeafOutputAmount = OSE$GreenLeafOutputAmount

#Model for original data set
model<-lm(GreenLeafOutputAmount~Tf +Hf +Tin+Tout+Rain+GreenLeafInputAmount,data = OSE)
model
summary(model)
summary(model)$r.squared

 
#9.Get the model residuals
model_residuals = model$residuals
model_residuals
# Plot the histogram
hist(model_residuals,type = "s") 
hist(model$residuals,
     main = "Histogram of model residuals [(Output)]",
     xlab = "Residuals",
     ylab = "Frequency",
     breaks = 30,
     ylim = c(0, 0.40),
     col = "lightblue",
     probability = TRUE)  # Set probability = TRUE for density
# Compute the density
density_data <- density(model$residuals)


# Add a normal distribution fit line
x <- seq(min(model$residuals), max(model$residuals), length = 100)
y <- dnorm(x, mean = mean(model$residuals), sd = sd(model$residuals))
lines(x, y, col = "black",lwd=2)

# Q-Q plot(check residual  are norml)
qqnorm(resid(model), main = "Normal Q-Q Plot of Residuals")
qqline(resid(model), col = "red", lwd = 2)
shapiro.test(resid(model))

#check hosce
plot(model$fitted.values, resid(model),
     xlab = "Fitted Values",
     ylab = "Residuals",
     main = "Residuals vs Fitted (Homoscedasticity Check)",
     pch = 19, col = "blue")

abline(h = 0, col = "red", lwd = 2)


# Q-Q plot
#data <- rnorm(100)  # Replace with your actual data
# Normal Q-Q plot for normality check
#qqnorm(model_residuals, main = "Normal Q-Q Plot ", xlab = "Quantiles of Data", ylab = "Quantiles of Standard Normal")
#qqline(data, col = "red", linetype = "dashed")  # Add reference line with customization

#Linearity
# Create scatter plot for independent
#3. Create scatter plot for independent
library(ggplot2)

# Define the fermentation temp
plot_fer_tem <- ggplot(OSE , aes(x =Tf, y = GreenLeafOutputAmount)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Scatter Plot of Output vs Fer_tem",
    x = "Fer_tem",
    y = "Output"
  ) +
  theme_minimal()
plot_fer_tem 
# Define the plot humadity
plot_humadity <- ggplot(OSE , aes(x =Hf, y =GreenLeafOutputAmount)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Scatter Plot of Output vs humadity",
    x = "humadity",
    y = "output"
  ) +
  theme_minimal()
plot_humadity

# Define the plot inlet
plot_inlet <- ggplot(OSE   , aes(x =Tin, y = GreenLeafOutputAmount)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Scatter Plot of inlet vs Output",
    x = "inlet",
    y = "Output"
  ) +
  theme_minimal()
plot_inlet

# Define the plot outlet

plot_outlet<- ggplot(OSE   , aes(x =Tout, y = GreenLeafOutputAmount)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Scatter Plot of Outlet vs Output",
    x = " Outlet",
    y = "Output"
  ) +
  theme_minimal()
plot_outlet

# Define the plot rain
plot_rain<- ggplot(OSE   , aes(x =Rain, y = GreenLeafOutputAmount)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Scatter Plot of Rain vs Output",
    x = " Rain",
    y = "Output"
  ) +
  theme_minimal()
plot_rain

# Define the plot green leaf amount

plot_greenleaf<- ggplot(OSE   , aes(x =GreenLeafInputAmount, y =GreenLeafOutputAmount)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Scatter Plot of GreenLeafAmount vs Output",
    x = " GreenLeafAmount",
    y = "Output"
  ) +
  theme_minimal()
plot_greenleaf

#13.multicollinearity
# Compute correlation matrix

library(corrplot)
cor_matrix <- cor(OSE)
corrplot(cor_matrix, method = "color",      # colorful squares
         type = "upper",                    # only upper triangle
         addCoef.col = "black",             # show correlation values
         tl.col = "black",                  # labels color
         tl.srt = 45,                       # labels rotation
         col = colorRampPalette(c("red", "white", "blue"))(200))  # color gradient

library(writexl)
write_xlsx(Tea, "dataset_new.xlsx")


#estimate model parameter
model2<-lm(GreenLeafOutputAmount~Tf +Hf+Tout+Rain+GreenLeafInputAmount,data = OSE)
model2
summary(model2)
summary(model2)$r.squared
anova(model,model2)

model3<-lm(GreenLeafOutputAmount~Tf +Tout+Rain+GreenLeafInputAmount,data = OSE)
model3
summary(model3)
summary(model3)$r.squared
anova(model2,model3)

model4<-lm(GreenLeafOutputAmount~Tf+Rain+GreenLeafInputAmount,data = OSE)
model4
summary(model4)
summary(model4)$r.squared
anova(model3,model4)

model5<-lm(GreenLeafOutputAmount~Rain+GreenLeafInputAmount,data = OSE)
model5
summary(model5)
summary(model5)$r.squared
anova(model4,model5)

anova(model)
anova(model5)
sum(anova(model)$"Sum Sq")
sum(anova(model5)$"Sum Sq")

qf(0.95, df1 = 7, df2 = 148)
AIC(model)      # full model       #if reduce model < full model =  reduce model is beter
AIC(model5)     # reduced model

BIC(model)
BIC(model5)

(sum(59731,196394,1013483,11037544,5563018,205597157)-sum(6041139,217413524))/1784

