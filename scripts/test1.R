#install.packages("rstudioapi")
#install.packages("forecast")
#install.packages("seastests")
#install.packages("urca")
#install.packages("AICcmodavg")
#install.packages("modelsummary")
install.packages("kableExtra")
library(seastests)
library(lubridate)
library(rstudioapi)
library(ggplot2)
library(forecast)
library(stargazer)
library(tseries)
library(dLagM)
library(lmtest)  
library(urca)
library(dplyr)
library(patchwork)
#library(modelsummary)
library(broom)
library(kableExtra)
#library(AICcmodavg)

setwd(dirname(getActiveDocumentContext()$path))
print(getwd()) 
data <- read.csv("../data/russia_losses_personnel.csv")
library(diffobj)

# DATA PROCESSING ----
data$loss <- 1
data$loss[1:1402] <-diff(data$personnel)


data$loss <- data$loss * -1
data$loss[1403] <- data$personnel[1403]
data$date <- ymd(data$date)
data$month <- month(data$date)
data$dayofmonth <- day(data$date)

data$lossdiff <- 1
data$lossdiff[1:1402] <-diff(data$loss)
data$month <- factor(data$month)
#test toho jestli maji mesice samy o sobe sezonost (jo lol)
fit <- lm(loss ~ month, data = data)
anova(fit)

data$summer <- as.integer(data$month %in% c(6, 7, 8))
fit <- lm(loss ~ summer, data = data)
summary(fit)

data$winter <- as.integer(data$month %in% c(1, 2, 12))
fit <- lm(loss ~ winter, data = data)
summary(fit)

mean(data$loss[data$winter==1])
mean(data$loss[data$winter==0])

mean(data$loss[data$summer==1])
mean(data$loss[data$summer==0])

mean(data$loss)


data$season <- case_when(
  data$month %in% c(1, 2, 12) ~ "Winter",
  data$month %in% 3:5  ~ "Spring",
  data$month %in% 6:8  ~ "Summer",
  data$month %in% 9:11 ~ "Autumn"
)
data$season <- factor(data$season, levels = c("Winter","Spring","Summer","Autumn"))

# Testing for stationarity ----
acf(data$loss)
pacf(data$loss)
adf.test(data$loss)
adf.test(data$lossdiff)
acf(data$lossdiff)
pacf(diff(data$loss))

# Testing for seasonality ----
ts_loss <- ts(data$lossdiff,frequency = 365)
ggseasonplot(x=ts_loss)
isSeasonal(ts_loss, test = "qs")
#nsdiffs(ts_loss)
acf(data$loss, lag.max = 800)
acf(diff(diff(ts_loss), lag = 91))
day <- factor(cycle(ts_loss))  
kruskal.test(data$loss ~ data$season)
# Zkouseni ruznych modelu ----


## GRID SEARCH BAYBEEEEEE LMAOOOOOO

arimaGridSearch <-function(p,d,q,data){
  bestBIC = Inf
  P = 0
  D = 0
  Q = 0
  for (i in 1:p){
    for (j in 1:d){
      for (k in 1:q){
        fit <- Arima(data,order=c(i,j,k))
        BIC <- BIC(fit)
        if (BIC < bestBIC) {
          bestBIC <- BIC
          P = fit$arma[1]
          D = fit$arma[6]
          Q = fit$arma[2]
          
        }
      }
    }
  }
  hyperparams <- list(P,D,Q)
  return(hyperparams)
}


arimaGridSearch(8,2,8,data$loss)

 
## ARMA 000 ----
arma000 <- arima(data$loss,order=c(0,0,0))
stargazer(arma000,type = "text", title = "ARIMA(0,0,0)", style = "all")
AIC(arma000)
res <- residuals(arma000)
acf(res)
adf.test(res)
checkresiduals(res)

## ARIMA 114
arima114 <- arima(data$loss,order=c(1,1,4))
stargazer(arima114,type = "text", title = "ARIMA(1,1,4)", style = "all")
BIC(arima114)
res <- residuals(arima114)
acf(res)
adf.test(res)
checkresiduals(res)

## Nejlepsi model z gridsearche ----
arima314 <-arima(data$loss,order=c(3,1,4))
AIC(arima314)
BIC(arima314)
AIC(arima314)+(2*7*(7+1))/(1403-7-1)
res<-residuals(arima314)
gazer <-stargazer(arima314,type = "text", title = "ARIMA(3,1,4)", style = "all")
acf(res)
adf.test(res)
checkresiduals(res)

### 2,1,3 ----
arima213 <-arima(data$loss,order=c(2,1,3))
AIC(arima213)
BIC(arima213)
AIC(arima213)+(2*7*(7+1))/(1403-7-1)
res<-residuals(arima213)
stargazer(arima213,type = "text", title = "ARIMA(3,1,4)", style = "all")
acf(res)
adf.test(res)
checkresiduals(res)
##Auto model bez sezonosti
auto.arima(data$loss,seasonal = TRUE)
auto_arima <- arima(data$loss,order=c(5,1,2))
AIC(auto_arima)
BIC(auto_arima)
AIC(auto_arima)+(2*8*(8+1))/(1403-8-1)
stargazer(auto_arima, type = "text", title = "ARIMA(5,1,2)", style = "all")
res <- residuals(auto_arima)
acf(res)
adf.test(res)
checkresiduals(res)
## Graf model ----
arima414 <-arima(data$loss,order=c(4,1,4))
AIC(arima414)
BIC(arima414)
AIC(arima414)+(2*9*(9+1))/(1403-9-1)
res<-residuals(arima414)
stargazer(arima414,type = "text", title = "ARIMA(3,1,4)", style = "all")
acf(res)
adf.test(res)
checkresiduals(res)




##Auto model se sezonosti ---- 
stargazer(lol)
auto_sarima <- arima(data$loss, order= c(4,1,4),seasonal=c(1,0,1),method="ML")
BIC(auto_sarima)
stargazer(auto_sarima, type = "text", title = "SARIMA(0,1,1)(0,0,1)", style = "all")

res <- residuals(auto_sarima)
acf(res)
adf.test(res)
checkresiduals(res)



##Sarima s diferencovanim MA ----
sarima_011_011 <-  arima(data$loss, order= c(0,1,1),seasonal=c(0,1,1),method="ML")
stargazer(sarima_011_011, type = "text", title = "SARIMA(0,1,1)(0,0,1)", style = "all")
res <- residuals(sarima_011_011)
acf(res)
adf.test(res)
checkresiduals(res)

###Swagmastr Čeněk ----
čeněk <-  arima(ts_loss, order= c(0,1,1),seasonal=c(0,1,1),method="ML",xreg=cbind(data$winter))
stargazer(čeněk, type = "text", title = "SARIMA(0,1,1)(0,0,1)", style = "all")
res <- residuals(čeněk)
acf(res)
adf.test(res)
checkresiduals(res)
### Linearni model ----
linmod <- lm(loss ~ month + day,data=data)
stargazer(linmod,type = "text", title = "SARIMA(0,1,1)(0,0,1)", style = "all")



#Outlier shennanigans ----
ggplot(data, aes(y=loss)) + 
  geom_boxplot()


res <- residuals(arima314)
res_std <- res / sd(res, na.rm = TRUE)
ao_ind <- which(abs(res_std) > 3)
ao_ind

data_loss_clean <- data[,c("day","loss")]
data_loss_clean$loss[ao_ind] <- NA

data_loss_imputed <- data_loss_clean
data_loss_imputed$loss <- na.interp(data_loss_clean$loss)

plot(data_loss_imputed$loss)
plot(data$loss)



# Forecasteni ----
# MUSIM Z NORMALNIHO arima objektu udelat forecast::Arima objekt !!!!!!!!!!
fc_orig <- forecast::forecast(arima314, h = 30)
autoplot(fc_orig) +
  coord_cartesian(
    xlim = c(length(data$loss) - 100, length(data$loss) + 30)
  ) +
  labs(
    title = "30-Day ARIMA Forecast (Zoomed)",
    x = "Time",
    y = "Value"
  )
arima314_imputed <-forecast::Arima(data_loss_imputed$loss,order=c(3,1,4))
fc_imputed <- forecast::forecast(arima314_imputed, h = 30)
autoplot(fc_imputed) +
  coord_cartesian(
    xlim = c(length(data$loss) - 100, length(data$loss) + 30)
  ) +
  labs(
    title = "30-Day ARIMA Forecast (Zoomed)",
    x = "Time",
    y = "Value"
  )

# Vizualizace ----
ggplot(data, aes(x=loss)) + 
  geom_histogram()


ggplot(data, aes(sample=loss)) +
  stat_qq()

ggplot(data, aes(x = day, y = personnel)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  ggtitle("Daily losses of Russian personnel") +
  labs(x = "Number of days since the start of the war", y = "Losses per day") +
  scale_x_continuous(
    breaks = seq(0, 1400, by = 180)
  )

ggplot(data, aes(x = day, y = personnel)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  ggtitle("Daily losses of Russian personnel") +
  labs(x = "Number of days since the start of the war", y = "Losses per day") +
  scale_x_continuous(
    breaks = seq(0, 1400, by = 180)
  )

monthly_avg <- data %>%
  group_by(month) %>%
  summarise(mean_value = mean(loss, na.rm = TRUE))
ggplot(monthly_avg, aes(x = factor(month), y = mean_value)) +
  geom_col(fill = "steelblue") +
  labs(
    x = "Month",
    y = "Average number of casualties per month",
    title = "Monthly Average Casualties"
  ) +
  theme_minimal()


## Jak udelat fancy ACF graf ----
data.ACF <- with(acf(data$loss, plot = FALSE), data.frame(lag, acf))
ggplot(data = data.ACF, aes(x = lag, y = acf)) +
  geom_hline(aes(yintercept = 0)) +
  geom_segment(aes(xend = lag, yend = 0), color = "#B10061") +
  ggtitle("ACF of daily losses") +
  labs(x = "Lag", y = "Autocorrelation") +
  scale_y_continuous(limits = c(0, 1)) +
  theme_bw()


##Base plot ----
ggplot(data, aes(x = day, y = loss)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  ggtitle("Daily losses of Russian personnel") +
  labs(x = "Number of days since the start of the war", y = "Losses per day") +
  scale_x_continuous(
    breaks = seq(0, 1400, by = 180)
  )

plot(diff(data$loss))

ggplot(data_loss_imputed, aes(x = day, y = loss)) +
  geom_line(color = "darkgreen", linewidth = 1) 

##Plot showing summer ----
ggplot(data, aes(x = day, y = loss)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  geom_vline(
    xintercept = data$day[data$month == 9 & data$dayofmonth == 1],  
    color = "orange", linetype = "dotted", linewidth = 0.7
  ) +
  geom_vline(
    xintercept = data$day[data$month == 6 & data$dayofmonth == 1],  
    color = "orange", linetype = "dotted", linewidth = 0.7
  )

##Plot showing winter ----
ggplot(data, aes(x = day, y = loss)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  geom_vline(
    xintercept = data$day[data$month == 12 & data$dayofmonth == 1],  
    color = "blue", linetype = "dashed", linewidth = 0.6
  ) +
  geom_vline(
    xintercept = data$day[data$month == 2 & data$dayofmonth == 28],  
    color = "blue", linetype = "dashed", linewidth = 0.6  ) +
  geom_vline(
    xintercept = data$day[data$month == 9 & data$dayofmonth == 1],  
    color = "orange", linetype = "dashed", linewidth = 0.6
  ) +
  geom_vline(
    xintercept = data$day[data$month == 6 & data$dayofmonth == 1],  
    color = "orange", linetype = "dashed", linewidth = 0.6
  )











###TABLE -----
model <- arima(data$loss, order = c(3, 1, 4))
coefs <- model$coef
ses   <- sqrt(diag(model$var.coef))
z <- coefs / ses
p <- 2 * (1 - pnorm(abs(z)))
s <- summary(model)
results <- data.frame(
  term = names(coefs),
  estimate = coefs,
  std.error = ses,
  p.value = p
) |>
  mutate(
    stars = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE            ~ ""
    ),
    Estimate = paste0(round(estimate, 3), stars),
    `Std. Error` = paste0("(", round(std.error, 3), ")")
  )
results = results[,c("Std. Error","Estimate")]
row.names()
results |>
  kable(
    caption = "ARIMA(3,1,4)",
    digits = 2,
    booktabs = TRUE,
    align = "c"
  ) |>
  kable_styling(
    full_width = FALSE,
    position = "center"
  )
