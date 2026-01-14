#MODEL SARIMAX DAN SARIMA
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
  arrange(month)

#define dummy dates (outliers)
pulse_comm_pandemik    <- as.Date("2020-04-01")
pulse_comm_bukanPandem <- as.Date("2024-05-01")
pulse_dom_bukanPandem  <- as.Date("2018-01-01")
pulse_dom_pandemik     <- as.Date("2020-05-01")

dat <- dat %>%
  mutate(
    pulse_comm = as.integer(month %in% c(pulse_comm_pandemik, pulse_comm_bukanPandem)),
    pulse_dom  = as.integer(month %in% c(pulse_dom_bukanPandem,  pulse_dom_pandemik))
  )

#create monthly time series objects and exogenous regressors
start_y <- year(min(dat$month))
start_m <- month(min(dat$month))
ts_comm <- ts(dat$local_commercial, start = c(start_y, start_m), frequency = 12)
ts_dom  <- ts(dat$local_domestic,   start = c(start_y, start_m), frequency = 12)
xreg_comm_all <- ts(dat$pulse_comm, start = c(start_y, start_m), frequency = 12)
xreg_dom_all  <- ts(dat$pulse_dom,  start = c(start_y, start_m), frequency = 12)

#FIRST COMPOSITION DATA (full training data)
train_comm <- ts_comm
train_dom  <- ts_dom

xreg_comm_train <- as.matrix(dat["pulse_comm"])
xreg_dom_train  <- as.matrix(dat["pulse_dom"])

#SARIMAX
fit_comm_dummy <- Arima(train_comm,
                        order = c(0,1,3),
                        seasonal = list(order = c(2,1,0), period = 12),
                        xreg = xreg_comm_train)
fit_dom_dummy  <- Arima(train_dom,
                        order = c(0,1,2),
                        seasonal = list(order = c(2,1,0), period = 12),
                        xreg = xreg_dom_train)

#SARIMA
fit_comm_noDummy <- Arima(train_comm,
                          order = c(0,1,3),
                          seasonal = list(order = c(2,1,0), period = 12))
fit_dom_noDummy  <- Arima(train_dom,
                          order = c(0,1,2),
                          seasonal = list(order = c(2,1,0), period = 12))

#plot local_commercial
plot(ts_comm, type="l", lwd=2, col="black",
     main="Sektor Industri, Komersial dan Perlombongan",
     ylab="Penggunaan Tenaga Elektrik (M kWh)", xlab="Masa")
lines(fitted(fit_comm_dummy), col="orange", lwd=2)
lines(fitted(fit_comm_noDummy), col="blue", lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar","Nilai Terlaras SARIMAX (dengan pemboleh ubah semu)","Nilai Terlaras SARIMA (tanpa pemboleh ubah semu)"),
       col=c("black","orange","blue"), lty=1, lwd=2, bty="n", cex=0.9)

#plot local_domestic
plot(ts_dom, type="l", lwd=2, col="black",
     main="Sektor Domestik dan Lampu Awam",
     ylab="Penggunaan Tenaga Elektrik (M kWh)", xlab="Masa")
lines(fitted(fit_dom_dummy), col="orange", lwd=2)
lines(fitted(fit_dom_noDummy), col="blue", lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar","Nilai Terlaras SARIMAX (dengan pemboleh ubah semu)","Nilai Terlaras SARIMA (tanpa pemboleh ubah semu)"),
       col=c("black","orange","blue"), lty=1, lwd=2, bty="n", cex=0.9)

#accuracy
acc_comm_dummy   <- accuracy(fit_comm_dummy)
acc_comm_noDummy <- accuracy(fit_comm_noDummy)
acc_dom_dummy    <- accuracy(fit_dom_dummy)
acc_dom_noDummy  <- accuracy(fit_dom_noDummy)

#SECOND COMPOSITION DATA (train: 2018-2022, test: 2023-2024)
train_end  <- c(2022, 12)     
test_start <- c(2023, 1)       
test_end   <- c(2024, 6)       

#split time series and xreg into training and testing
train_comm <- window(ts_comm, end = train_end)
test_comm  <- window(ts_comm, start = test_start, end = test_end)
train_dom  <- window(ts_dom,  end = train_end)
test_dom   <- window(ts_dom,  start = test_start, end = test_end)
xreg_comm_train <- window(xreg_comm_all, end = train_end)
xreg_comm_test  <- window(xreg_comm_all, start = test_start, end = test_end)
xreg_dom_train  <- window(xreg_dom_all,  end = train_end)
xreg_dom_test   <- window(xreg_dom_all,  start = test_start, end = test_end)


#SARIMAX
fit_comm_dummy <- Arima(train_comm,
                        order = c(0,1,3),
                        seasonal = list(order = c(2,1,0), period = 12),
                        xreg = xreg_comm_train)
fit_dom_dummy <- Arima(train_dom,
                       order = c(0,1,2),
                       seasonal = list(order = c(2,1,0), period = 12),
                       xreg = xreg_dom_train)

#SARIMA
fit_comm_noDummy <- Arima(train_comm,
                          order = c(0,1,3),
                          seasonal = list(order = c(2,1,0), period = 12))
fit_dom_noDummy  <- Arima(train_dom,
                          order = c(0,1,2),
                          seasonal = list(order = c(2,1,0), period = 12))

#SARIMAX & SARIMA forecast
fc_comm_dummy <- forecast(fit_comm_dummy, h = length(test_comm), xreg = xreg_comm_test)
fc_dom_dummy  <- forecast(fit_dom_dummy,  h = length(test_dom),  xreg = xreg_dom_test)
fc_comm_noDummy <- forecast(fit_comm_noDummy, h = length(test_comm))
fc_dom_noDummy  <- forecast(fit_dom_noDummy,  h = length(test_dom))

#accuracy
acc_comm_dummy   <- accuracy(fc_comm_dummy,   test_comm)
acc_comm_noDummy <- accuracy(fc_comm_noDummy, test_comm)
acc_dom_dummy    <- accuracy(fc_dom_dummy,    test_dom)
acc_dom_noDummy  <- accuracy(fc_dom_noDummy,  test_dom)

#plot local_commercial
plot(ts_comm, type="l", lwd=2, col="black",
     main="Sektor Industri, Komersial dan Perlombongan",
     ylab="Penggunaan Tenaga Elektrik (M kWh)", xlab="Masa")
lines(fc_comm_dummy$mean,   col="orange", lwd=2)
lines(fc_comm_noDummy$mean, col="blue",   lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar","Ramalan SARIMAX (dengan pemboleh ubah semu)","Ramalan SARIMA (tanpa pemboleh ubah semu)"),
       col=c("black","orange","blue"), lty=1, lwd=2, bty="n", cex=0.9)

#plot local_domestic
plot(ts_dom, type="l", lwd=2, col="black",
     main="Sektor Domestik dan Lampu Awam",
     ylab="Penggunaan Tenaga Elektrik (M kWh)", xlab="Masa")
lines(fc_dom_dummy$mean,   col="orange", lwd=2)
lines(fc_dom_noDummy$mean, col="blue",   lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar","Ramalan SARIMAX (dengan pemboleh ubah semu)","Ramalan SARIMA (tanpa pemboleh ubah semu)"),
       col=c("black","orange","blue"), lty=1, lwd=2, bty="n", cex=0.9)

#THIRD COMPOSITION DATA (train: 2018-2021, test: 2022)
train_end  <- c(2021, 12)     
test_start <- c(2022, 1)       
test_end   <- c(2022, 12)

#split time series and xreg into training and testing
train_comm <- window(ts_comm, end = train_end)
test_comm  <- window(ts_comm, start = test_start, end = test_end)
train_dom  <- window(ts_dom,  end = train_end)
test_dom   <- window(ts_dom,  start = test_start, end = test_end)
xreg_comm_train <- window(xreg_comm_all, end = train_end)
xreg_comm_test  <- window(xreg_comm_all, start = test_start, end = test_end)
xreg_dom_train  <- window(xreg_dom_all,  end = train_end)
xreg_dom_test   <- window(xreg_dom_all,  start = test_start, end = test_end)

#SARIMAX
fit_comm_dummy <- Arima(train_comm,
                        order = c(0,1,3),
                        seasonal = list(order = c(2,1,0), period = 12),
                        xreg = xreg_comm_train)
fit_dom_dummy <- Arima(train_dom,
                       order = c(0,1,2),
                       seasonal = list(order = c(2,1,0), period = 12),
                       xreg = xreg_dom_train)

#SARIMA
fit_comm_noDummy <- Arima(train_comm,
                          order = c(0,1,3),
                          seasonal = list(order = c(2,1,0), period = 12))
fit_dom_noDummy  <- Arima(train_dom,
                          order = c(0,1,2),
                          seasonal = list(order = c(2,1,0), period = 12))

#SARIMAX & SARIMA forecast
fc_comm_dummy <- forecast(fit_comm_dummy, h = length(test_comm), xreg = xreg_comm_test)
fc_dom_dummy  <- forecast(fit_dom_dummy,  h = length(test_dom),  xreg = xreg_dom_test)
fc_comm_noDummy <- forecast(fit_comm_noDummy, h = length(test_comm))
fc_dom_noDummy  <- forecast(fit_dom_noDummy,  h = length(test_dom))

#accuracy
acc_comm_dummy   <- accuracy(fc_comm_dummy,   test_comm)
acc_comm_noDummy <- accuracy(fc_comm_noDummy, test_comm)
acc_dom_dummy    <- accuracy(fc_dom_dummy,    test_dom)
acc_dom_noDummy  <- accuracy(fc_dom_noDummy,  test_dom)

#plot until 2022 only
ts_comm_2022 <- window(ts_comm, end = c(2022, 12))
ts_dom_2022  <- window(ts_dom,  end = c(2022, 12))

#plot local_commercial
plot(ts_comm_2022, type="l", lwd=2, col="black",
     main="Sektor Industri, Komersial dan Perlombongan",
     xlab="Masa", ylab="Penggunaan Tenaga Elektrik (M kWh)")
lines(fc_comm_dummy$mean,   col="orange", lwd=2)
lines(fc_comm_noDummy$mean, col="blue",   lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar","Ramalan SARIMAX (dengan pemboleh ubah semu)","Ramalan SARIMA (tanpa pemboleh ubah semu)"),
       col=c("black","orange","blue"), lty=1, lwd=2, bty="n")

#plot local_domestic
plot(ts_dom_2022, type="l", lwd=2, col="black",
     main="Sektor Domestik dan Lampu Awam",
     xlab="Masa", ylab="Penggunaan Tenaga Elektrik (M kWh)")
lines(fc_dom_dummy$mean,   col="orange", lwd=2)
lines(fc_dom_noDummy$mean, col="blue",   lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar","Ramalan SARIMAX (dengan pemboleh ubah semu)","Ramalan SARIMA (tanpa pemboleh ubah semu)"),
       col=c("black","orange","blue"), lty=1, lwd=2, bty="n")

#MODEL XGBOOST
#install packages
install.packages(c("dplyr","tidyr","lubridate","xgboost","forecast"))
library(dplyr)
library(tidyr)
library(lubridate)
library(xgboost)
library(forecast)

#import data
data <- read.csv(file.choose(), header = TRUE)
data$date <- dmy(data$date)

dat <- data %>%
  mutate(month = floor_date(date, "month"),
         sector = tolower(sector),
         consumption = as.numeric(consumption)) %>%
  filter(sector %in% c("local_commercial","local_domestic")) %>%
  pivot_wider(names_from = sector, values_from = consumption) %>%
  arrange(month) %>%
  rename(y_com = local_commercial, y_dom = local_domestic)

#feature: pulse dummy + month as categorical feature + lag feature
dat2 <- dat %>%
  mutate(
    pulse_comm = as.integer(month %in% as.Date(c("2020-04-01","2024-05-01"))),
    pulse_dom  = as.integer(month %in% as.Date(c("2018-01-01","2020-05-01"))),
    mon = factor(month(month), levels = 1:12, labels = month.abb),
    c_l1 = lag(y_com, 1), c_l2 = lag(y_com, 2), c_l3 = lag(y_com, 3),
    d_l1 = lag(y_dom, 1), d_l2 = lag(y_dom, 2), d_l3 = lag(y_dom, 3)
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

#FIRST COMPOSITION DATA (full training data)
#SEKTOR INDUSTRI, KOMERSIAL DAN PERLOMBONGAN (local_commercial)
yc <- dat2$y_com

Xc_d  <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon + pulse_comm + pulse_dom - 1, data = dat2)
Xc_nd <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon - 1, data = dat2)

#train model
mdl_com_d  <- fit_xgb(Xc_d,  yc)
mdl_com_nd <- fit_xgb(Xc_nd, yc)

#in-sample predictions
pred_com_d  <- predict(mdl_com_d,  xgb.DMatrix(Xc_d))
pred_com_nd <- predict(mdl_com_nd, xgb.DMatrix(Xc_nd))

#in-sample accuracy
acc_xgb_comm_dummy_train   <- accuracy(pred_com_d,  yc)
acc_xgb_comm_noDummy_train <- accuracy(pred_com_nd, yc)

#plot
plot(dat2$month, yc, type="l", col="black", lwd=2,
     main="XGBoost – Sektor Industri, Komersial dan Perlombongan",
     xlab="Masa", ylab="Penggunaan Tenaga Elektrik (M kWh)",
     ylim=range(c(yc, pred_com_d, pred_com_nd), na.rm=TRUE))
lines(dat2$month, pred_com_d,  col="green", lwd=2)
lines(dat2$month, pred_com_nd, col="purple",   lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar","Nilai Terlaras XGBoost (dengan pemboleh ubah semu)","Nilai Terlaras XGBoost (tanpa pemboleh ubah semu)"),
       col=c("black","green","purple"), lty=1, lwd=2, bty="n", cex=0.9)

#SEKTOR DOMESTIK DAN LAMPU AWAM (local_domestic)
yd <- dat2$y_dom

Xd_d  <- model.matrix(~ d_l1 + d_l2 + d_l3 + mon + pulse_comm + pulse_dom - 1, data = dat2)
Xd_nd <- model.matrix(~ d_l1 + d_l2 + d_l3 + mon - 1, data = dat2)

#train model
mdl_dom_d  <- fit_xgb(Xd_d,  yd)
mdl_dom_nd <- fit_xgb(Xd_nd, yd)

#in-sample predictions
pred_dom_d  <- predict(mdl_dom_d,  xgb.DMatrix(Xd_d))
pred_dom_nd <- predict(mdl_dom_nd, xgb.DMatrix(Xd_nd))

rr#in-sample accuracy
acc_xgb_dom_dummy_train   <- accuracy(pred_dom_d,  yd)
acc_xgb_dom_noDummy_train <- accuracy(pred_dom_nd, yd)

#plot
plot(dat2$month, yd, type="l", col="black", lwd=2,
     main="XGBoost – Sektor Domestik dan Lampu Awam",
     xlab="Masa", ylab="Penggunaan Tenaga Elektrik (M kWh)",
     ylim=range(c(yd, pred_dom_d, pred_dom_nd), na.rm=TRUE))
lines(dat2$month, pred_dom_d,  col="green", lwd=2)
lines(dat2$month, pred_dom_nd, col="purple",   lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar","Nilai Terlaras XGBoost (dengan pemboleh ubah semu)","Nilai Terlaras XGBoost (tanpa pemboleh ubah semu)"),
       col=c("black","green","purple"), lty=1, lwd=2, bty="n", cex=0.9)

acc_xgb_comm_dummy_train
acc_xgb_comm_noDummy_train
acc_xgb_dom_dummy_train
acc_xgb_dom_noDummy_train

#SECOND COMPOSITION DATA (test: 2018–2022, train: 2023–2024)

tr <- dat2 %>% filter(month <= as.Date("2022-12-01"))
te <- dat2 %>% filter(month >= as.Date("2023-01-01"),
                      month <= as.Date("2024-06-01"))

#SEKTOR INDUSTRI, KOMERSIAL DAN PERLOMBONGAN (local_commercial)
yc_tr <- tr$y_com
yc_te <- te$y_com

#with dummy variables
Xc_tr_d <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon + pulse_comm + pulse_dom - 1, data = tr)
Xc_te_d <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon + pulse_comm + pulse_dom - 1, data = te)

mdl_com_d <- fit_xgb(Xc_tr_d, yc_tr)

pred_com_d_tr <- predict(mdl_com_d, xgb.DMatrix(Xc_tr_d))
pred_com_d_te <- predict(mdl_com_d, xgb.DMatrix(Xc_te_d))

#without dummy variables
Xc_tr_nd <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon - 1, data = tr)
Xc_te_nd <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon - 1, data = te)

mdl_com_nd <- fit_xgb(Xc_tr_nd, yc_tr)

pred_com_nd_tr <- predict(mdl_com_nd, xgb.DMatrix(Xc_tr_nd))
pred_com_nd_te <- predict(mdl_com_nd, xgb.DMatrix(Xc_te_nd))

#accuracy
acc_xgb_comm_dummy_train_k2    <- accuracy(pred_com_d_tr,  yc_tr)
acc_xgb_comm_dummy_test_k2     <- accuracy(pred_com_d_te,  yc_te)
acc_xgb_comm_noDummy_train_k2  <- accuracy(pred_com_nd_tr, yc_tr)
acc_xgb_comm_noDummy_test_k2   <- accuracy(pred_com_nd_te, yc_te)

#plot
plot(tr$month, tr$y_com, type="l", col="black", lwd=2,
     main="XGBoost – Sektor Industri, Komersial dan Perlombongan",
     xlab="Masa", ylab="Penggunaan Tenaga Elektrik (M kWh)",
     xlim=range(c(tr$month, te$month)),
     ylim=range(c(tr$y_com, yc_te, pred_com_d_te, pred_com_nd_te), na.rm=TRUE))
lines(te$month, yc_te,          col="black",  lwd=2)
lines(te$month, pred_com_d_te,  col="green",  lwd=2)
lines(te$month, pred_com_nd_te, col="purple", lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar",
                "Ramalan XGBoost (dengan pemboleh ubah semu)",
                "Ramalan XGBoost (tanpa pemboleh ubah semu)"),
       col=c("black","green","purple"), lty=1, lwd=2, bty="n", cex=0.9)

#SEKTOR DOMESTIK DAN LAMPU AWAM (local_domestic)
yd_tr <- tr$y_dom
yd_te <- te$y_dom

#with dummy variables
Xd_tr_d <- model.matrix(~ d_l1 + d_l2 + d_l3 + mon + pulse_comm + pulse_dom - 1, data = tr)
Xd_te_d <- model.matrix(~ d_l1 + d_l2 + d_l3 + mon + pulse_comm + pulse_dom - 1, data = te)

mdl_dom_d <- fit_xgb(Xd_tr_d, yd_tr)

pred_dom_d_tr <- predict(mdl_dom_d, xgb.DMatrix(Xd_tr_d))
pred_dom_d_te <- predict(mdl_dom_d, xgb.DMatrix(Xd_te_d))

#without dummy variables
Xd_tr_nd <- model.matrix(~ d_l1 + d_l2 + d_l3 + mon - 1, data = tr)
Xd_te_nd <- model.matrix(~ d_l1 + d_l2 + d_l3 + mon - 1, data = te)

mdl_dom_nd <- fit_xgb(Xd_tr_nd, yd_tr)

pred_dom_nd_tr <- predict(mdl_dom_nd, xgb.DMatrix(Xd_tr_nd))
pred_dom_nd_te <- predict(mdl_dom_nd, xgb.DMatrix(Xd_te_nd))

#accuracy
acc_xgb_dom_dummy_train_k2   <- accuracy(pred_dom_d_tr,  yd_tr)
acc_xgb_dom_dummy_test_k2     <- accuracy(pred_dom_d_te,  yd_te)
acc_xgb_dom_noDummy_train_k2  <- accuracy(pred_dom_nd_tr, yd_tr)
acc_xgb_dom_noDummy_test_k2   <- accuracy(pred_dom_nd_te, yd_te)

#plot
plot(tr$month, tr$y_dom, type="l", col="black", lwd=2,
     main="XGBoost – Sektor Domestik dan Lampu Awam",
     xlab="Masa", ylab="Penggunaan Tenaga Elektrik (M kWh)",
     xlim=range(c(tr$month, te$month)),
     ylim=range(c(tr$y_dom, yd_te, pred_dom_d_te, pred_dom_nd_te), na.rm=TRUE))
lines(te$month, yd_te,          col="black",  lwd=2)
lines(te$month, pred_dom_d_te,  col="green",  lwd=2)
lines(te$month, pred_dom_nd_te, col="purple", lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar",
                "Ramalan XGBoost (dengan pemboleh ubah semu)",
                "Ramalan XGBoost (tanpa pemboleh ubah semu)"),
       col=c("black","green","purple"), lty=1, lwd=2, bty="n", cex=0.9)

acc_xgb_comm_dummy_train_k2 
acc_xgb_comm_dummy_test_k2 
acc_xgb_comm_noDummy_train_k2 
acc_xgb_comm_noDummy_test_k2 

acc_xgb_dom_dummy_train_k2 
acc_xgb_dom_dummy_test_k2 
acc_xgb_dom_noDummy_train_k2 
acc_xgb_dom_noDummy_test_k2 

#THIRD COMPOSIITON DATA (train: 2018–2021, test: 2022)

tr <- dat2 %>% filter(month <= as.Date("2021-12-01"))
te <- dat2 %>% filter(month >= as.Date("2022-01-01"),
                      month <= as.Date("2022-12-01"))

#SEKTOR INDUSTRI, KOMERSIAL DAN PERLOMBONGAN (local_commercial)
yc_tr <- tr$y_com
yc_te <- te$y_com

#with dummy variables
Xc_tr_d <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon + pulse_comm + pulse_dom - 1, data = tr)
Xc_te_d <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon + pulse_comm + pulse_dom - 1, data = te)

mdl_com_d <- fit_xgb(Xc_tr_d, yc_tr)

pred_com_d_tr <- predict(mdl_com_d, xgb.DMatrix(Xc_tr_d))
pred_com_d_te <- predict(mdl_com_d, xgb.DMatrix(Xc_te_d))

#without dummy variables
Xc_tr_nd <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon - 1, data = tr)
Xc_te_nd <- model.matrix(~ c_l1 + c_l2 + c_l3 + mon - 1, data = te)

mdl_com_nd <- fit_xgb(Xc_tr_nd, yc_tr)

pred_com_nd_tr <- predict(mdl_com_nd, xgb.DMatrix(Xc_tr_nd))
pred_com_nd_te <- predict(mdl_com_nd, xgb.DMatrix(Xc_te_nd))

#accuracy
acc_xgb_comm_dummy_train_k3   <- accuracy(pred_com_d_tr,  yc_tr)
acc_xgb_comm_dummy_test_k3    <- accuracy(pred_com_d_te,  yc_te)
acc_xgb_comm_noDummy_train_k3 <- accuracy(pred_com_nd_tr, yc_tr)
acc_xgb_comm_noDummy_test_k3  <- accuracy(pred_com_nd_te, yc_te)

#plot
plot(tr$month, tr$y_com, type="l", col="black", lwd=2,
     main="XGBoost – Sektor Industri, Komersial dan Perlombongan",
     xlab="Masa", ylab="Penggunaan Tenaga Elektrik (M kWh)",
     xlim=range(c(tr$month, te$month)),
     ylim=range(c(tr$y_com, yc_te, pred_com_d_te, pred_com_nd_te), na.rm=TRUE))
lines(te$month, yc_te,          col="black",  lwd=2)
lines(te$month, pred_com_d_te,  col="green",  lwd=2)
lines(te$month, pred_com_nd_te, col="purple", lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar","Ramalan XGBoost (dengan pemboleh ubah semu)","Ramalan XGBoost (tanpa pemboleh ubah semu)"),
       col=c("black","green","purple"), lty=1, lwd=2, bty="n", cex=0.9)

#SEKTOR DOMESTIK DAN LAMPU AWAM (local_domestic)
yd_tr <- tr$y_dom
yd_te <- te$y_dom

#with dummy variables
Xd_tr_d <- model.matrix(~ d_l1 + d_l2 + d_l3 + mon + pulse_comm + pulse_dom - 1, data = tr)
Xd_te_d <- model.matrix(~ d_l1 + d_l2 + d_l3 + mon + pulse_comm + pulse_dom - 1, data = te)

mdl_dom_d <- fit_xgb(Xd_tr_d, yd_tr)

pred_dom_d_tr <- predict(mdl_dom_d, xgb.DMatrix(Xd_tr_d))
pred_dom_d_te <- predict(mdl_dom_d, xgb.DMatrix(Xd_te_d))

#without dummy variables
Xd_tr_nd <- model.matrix(~ d_l1 + d_l2 + d_l3 + mon - 1, data = tr)
Xd_te_nd <- model.matrix(~ d_l1 + d_l2 + d_l3 + mon - 1, data = te)

mdl_dom_nd <- fit_xgb(Xd_tr_nd, yd_tr)

pred_dom_nd_tr <- predict(mdl_dom_nd, xgb.DMatrix(Xd_tr_nd))
pred_dom_nd_te <- predict(mdl_dom_nd, xgb.DMatrix(Xd_te_nd))

#accuracy
acc_xgb_dom_dummy_train_k3   <- accuracy(pred_dom_d_tr,  yd_tr)
acc_xgb_dom_dummy_test_k3    <- accuracy(pred_dom_d_te,  yd_te)
acc_xgb_dom_noDummy_train_k3 <- accuracy(pred_dom_nd_tr, yd_tr)
acc_xgb_dom_noDummy_test_k3  <- accuracy(pred_dom_nd_te, yd_te)

#plot
plot(tr$month, tr$y_dom, type="l", col="black", lwd=2,
     main="XGBoost – Sektor Domestik dan Lampu Awam",
     xlab="Masa", ylab="Penggunaan Tenaga Elektrik (M kWh)",
     xlim=range(c(tr$month, te$month)),
     ylim=range(c(tr$y_dom, yd_te, pred_dom_d_te, pred_dom_nd_te), na.rm=TRUE))
lines(te$month, yd_te,          col="black",  lwd=2)
lines(te$month, pred_dom_d_te,  col="green",  lwd=2)
lines(te$month, pred_dom_nd_te, col="purple", lwd=2)
legend("topleft",
       legend=c("Nilai Sebenar","Ramalan XGBoost (dengan pemboleh ubah semu)","Ramalan XGBoost (tanpa pemboleh ubah semu)"),
       col=c("black","green","purple"), lty=1, lwd=2, bty="n", cex=0.9)

acc_xgb_comm_dummy_train_k3
acc_xgb_comm_dummy_test_k3
acc_xgb_comm_noDummy_train_k3
acc_xgb_comm_noDummy_test_k3

acc_xgb_dom_dummy_train_k3
acc_xgb_dom_dummy_test_k3
acc_xgb_dom_noDummy_train_k3
acc_xgb_dom_noDummy_test_k3
