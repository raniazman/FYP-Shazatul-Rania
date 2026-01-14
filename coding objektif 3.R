#6 MONTH FORECAST - Sektor Industri, Komersial dan Perlombongan (local_commercial)
#XGBoost without dummy variables
#install packages
install.packages(c("dplyr","tidyr","lubridate","xgboost","knitr"))
library(dplyr)
library(tidyr)
library(lubridate)
library(xgboost)
library(knitr)

#import data
data <- read.csv(file.choose(), header = TRUE)
data$date <- dmy(data$date)

dat <- data %>%
  mutate(
    month = floor_date(date, "month"),
    sector = tolower(sector),
    consumption = as.numeric(consumption)
  ) %>%
  filter(sector %in% c("local_commercial","local_domestic")) %>%
  pivot_wider(names_from = sector, values_from = consumption) %>%
  arrange(month) %>%
  rename(y_com = local_commercial)

#month as categorical feature + lag features
dat2 <- dat %>%
  mutate(
    mon  = factor(month(month), levels = 1:12, labels = month.abb),
    c_l1 = lag(y_com, 1),
    c_l2 = lag(y_com, 2),
    c_l3 = lag(y_com, 3)
  )

dat2 <- dat2[4:nrow(dat2), ]

#XGBoost training function
fit_xgb <- function(X_tr, y_tr) {
  set.seed(123)
  params <- list(
    objective        = "reg:squarederror",
    max_depth        = 4,
    eta              = 0.1,
    subsample        = 0.5,
    colsample_bytree = 0.5,
    nthread          = 1,
    seed             = 123,
    seed_per_iteration = TRUE
  )
  xgb.train(
    params  = params,
    data    = xgb.DMatrix(X_tr, label = y_tr),
    nrounds = 400
  )
}

#train model with all available data
y_all <- dat2$y_com
X_all <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon - 1, data = dat2)

mdl_all <- fit_xgb(X_all, y_all)

#6-month forecasting
h <- 6
y_hist <- y_all
last_month <- max(dat2$month)

future_months <- seq(last_month %m+% months(1), by = "1 month", length.out = h)
future_preds  <- numeric(h)

for (i in 1:h) {
  new_month <- future_months[i]

  newdata <- data.frame(
    c_l1 = tail(y_hist, 1),
    c_l2 = tail(y_hist, 2)[1],
    c_l3 = tail(y_hist, 3)[1],
    mon  = factor(month(new_month), levels = 1:12, labels = month.abb)
  )

  X_new <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon - 1, data = newdata)
  future_preds[i] <- as.numeric(predict(mdl_all, xgb.DMatrix(X_new)))

  y_hist <- c(y_hist, future_preds[i])
}

ramalan_xgb_comm_noDummy <- data.frame(
  Bulan   = future_months,
  Ramalan = future_preds
)
print(ramalan_xgb_comm_noDummy)

#plot
plot(dat2$month, dat2$y_com, type = "l", col = "black", lwd = 2,
     main = "Ramalan 6 Bulan – Sektor Industri, Komersial dan Perlombongan",
     xlab = "Masa", ylab = "Penggunaan Tenaga Elektrik (M kWh)",
     xlim = range(c(dat2$month, future_months)),
     ylim = range(c(dat2$y_com, future_preds), na.rm = TRUE))
lines(future_months, future_preds, col = "red", lwd = 2)
abline(v = max(dat2$month), lty = 2)
legend("topleft",
       legend = c("Nilai Sebenar", "Nilai Ramalan (XGBoost tanpa pemboleh ubah semu)"),
       col = c("black","red"), lty = 1, lwd = 2, bty = "n", cex = 0.9)

#6 MONTH FORECAST - Sektor Domestik dan Lampu Awam (local_domestic)
#SARIMA without dummy variables
#install packages
install.packages(c("dplyr","tidyr","lubridate","forecast","knitr"))
library(dplyr)
library(tidyr)
library(lubridate)
library(forecast)
library(knitr)

#import data
data <- read.csv(file.choose(), header = TRUE)
data$date <- dmy(data$date)

dat <- data %>%
  mutate(
    month = floor_date(date, "month"),
    sector = tolower(sector),
    consumption = as.numeric(consumption)
  ) %>%
  filter(sector %in% c("local_commercial","local_domestic")) %>%
  pivot_wider(names_from = sector, values_from = consumption) %>%
  arrange(month) %>%
  rename(
    y_com = local_commercial,
    y_dom = local_domestic
  )

#create monthly time series object
start_y <- year(min(dat$month))
start_m <- month(min(dat$month))
ts_dom <- ts(dat$y_dom, start = c(start_y, start_m), frequency = 12)

#fit model
fit_dom_noDummy <- Arima(
  ts_dom,
  order = c(0,1,2),
  seasonal = list(order = c(2,1,0), period = 12)
)

#6-month forecast
fc_dom_6 <- forecast(fit_dom_noDummy, h = 6)
print(fc_dom_6)

#plot
plot(fc_dom_6,
     main = "Ramalan 6 Bulan – Sektor Domestik dan Lampu Awam",
     ylab = "Penggunaan Tenaga Elektrik",
     xlab = "Masa",
     col = "black",
     lwd = 2,
     fcol = "red",
     flwd = 2,
     xaxt = "n")
axis(1, at = c(2018, 2020, 2022, 2024), labels = c(2018, 2020, 2022, 2024))
last_time <- time(fc_dom_6$x)[length(fc_dom_6$x)]
abline(v = last_time, lty = 2)
legend("topleft",
       legend = c("Nilai Sebenar", "Nilai Ramalan SARIMA (tanpa pemboleh ubah semu)"),
       col = c("black","red"),
       lty = 1, lwd = 2, bty = "n")


