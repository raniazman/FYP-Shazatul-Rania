#install package
install.packages(c("seastests","solitude","dplyr","lubridate","tidyr","forecast","ggplot2","tseries"))
library(seastests)
library(solitude)
library(dplyr)
library(lubridate)
library(tidyr)
library(forecast)
library(ggplot2)
library(tseries)

#import data
data <- read.csv(file.choose(), header = TRUE)
data$date <- dmy(data$date)

#convert to wide format (one sector, one column)
dat_wide <- data %>%
  mutate(sector = tolower(sector),
         consumption = as.numeric(consumption)) %>%
  filter(sector %in% c("local_commercial","local_domestic")) %>%
  pivot_wider(names_from = sector, values_from = consumption) %>%
  arrange(date)

#create time series objects
ts_comm <- ts(dat_wide$local_commercial,
              start = c(year(min(dat_wide$date)), month(min(dat_wide$date))),
              frequency = 12)

ts_dom <- ts(dat_wide$local_domestic,
             start = c(year(min(dat_wide$date)), month(min(dat_wide$date))),
             frequency = 12)

#time series decomposition method
plot(decompose(ts_comm))
plot(decompose(ts_dom))

#seasonality test
isSeasonal(ts_comm, test = "combined")
isSeasonal(ts_dom,  test = "combined")

#autoarima model selection
fit_comm <- auto.arima(ts_comm)
fit_dom  <- auto.arima(ts_dom)
fit_comm
fit_dom

#arima model selection with d=1 and D=1
fit_comm_d1D1 <- auto.arima(ts_comm, d=1, D=1, stepwise = FALSE, approximation = FALSE)
fit_dom_d1D1 <- auto.arima(ts_dom, d=1, D=1, stepwise = FALSE, approximation = FALSE)                                      
fit_comm_d1D1
fit_dom_d1D1

#outlier detection - isolation forest method
contamination <- 0.02
ntrees <- 100
detect_if <- function(x){
  iso <- isolationForest$new(num_trees = ntrees,
                             sample_size = min(256, length(x)),
                             seed = 123)
  iso$fit(data.frame(value = as.numeric(x)))
  score <- iso$predict(data.frame(value = as.numeric(x)))$anomaly_score
  thr <- quantile(score, 1 - contamination)

  data.frame(value = as.numeric(x),
             anomaly_score = score,
             outlier = ifelse(score >= thr, "Yes", "No"))
}

out_comm <- detect_if(ts_comm)
out_dom  <- detect_if(ts_dom)
out_comm[out_comm$outlier == "Yes", ]
out_dom[out_dom$outlier == "Yes", ]

#plot local_commercial
ggplot(dat_wide, aes(date, local_commercial)) +
  geom_line() +
  geom_point(aes(color = out_comm$outlier)) +
  scale_color_manual(
    values = c("No"="black","Yes"="red"),
    labels = c("No"="Tidak","Yes"="Ya")
  ) +
  labs(title="Hutan Pengasingan — Sektor Industri, Komersial dan Perlombongan",
       x="Tarikh", y="Penggunaan Tenaga Elektrik (M kWh)",
       color="Nilai Terpencil") +
  theme_minimal()

#plot local_domestic
ggplot(dat_wide, aes(date, local_domestic)) +
  geom_line() +
  geom_point(aes(color = out_dom$outlier)) +
  scale_color_manual(
    values = c("No"="black","Yes"="red"),
    labels = c("No"="Tidak","Yes"="Ya")
  ) +
  labs(title="Hutan Pengasingan — Sektor Domestik dan Lampu Awam",
       x="Tarikh", y="Penggunaan Tenaga Elektrik (M kWh)",
       color="Nilai Terpencil") +
  theme_minimal()

#stationary test
adf.test(ts_comm)
kpss.test(ts_comm)
adf.test(ts_dom)
kpss.test(ts_dom)

#differencing (d=1, D=1)
ts_comm_d1D1 <- diff(diff(ts_comm, differences = 1), lag = 12, differences = 1)
ts_dom_d1D1  <- diff(diff(ts_dom,  differences = 1), lag = 12, differences = 1)

#stationary test after differencing
adf.test(ts_comm_d1D1)
kpss.test(ts_comm_d1D1)
adf.test(ts_dom_d1D1)
kpss.test(ts_dom_d1D1)

#cross-correlation function
ccf(ts_comm_d1D1, ts_dom_d1D1, lag.max = 12,
    main = "CCF Sektor Industri, Komersial dan Perlombongan dengan Sektor Domestik dan Lampu Awam")

c <- ccf(ts_comm_d1D1, ts_dom_d1D1, lag.max = 12, plot = FALSE)
n <- length(ts_comm_d1D1)
res <- data.frame(
  lag  = c$lag * frequency(ts_comm),
  corr = c$acf,
  pval = 2 * (1 - pnorm(abs(c$acf) * sqrt(n)))
)

#display significant lags
res[res$pval < 0.05, ]


