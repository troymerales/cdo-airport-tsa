library(ggplot2)
library(dplyr)
library(tidyr)

#------Load Data-------
passenger <- read.csv("airline passenger data.csv")

x <- ts(passenger, start = c(2001, 1), frequency = 12)

df <- data.frame(
  value = as.numeric(x),
  time = time(x)
) %>%
  mutate(
    Year = floor(time),
    Month = cycle(x),
    MonthLabel = factor(month.abb[Month], levels = month.abb)
  )


#------Trend Plot-------
p1 <- ggplot(df, aes(x = time, y = value)) +
  geom_line(color = "black", linewidth = 1) +
  scale_x_continuous(breaks = 2001:2010) +
  labs(
    title = "Historical Plot of Monthly Airline Passengers of Two Airports in CDO City from 2001 to 2010",
    x = "Year",
    y = "Airline Passengers"
  ) +
  theme_minimal()
ggsave("historical_plot.png", plot = p1, width = 9, height = 5, dpi = 300)

#------Monthly Plot-------
p2 <- ggplot(df, aes(x = MonthLabel, y = value, group = Year, color = factor(Year))) +
  geom_line(linewidth = 1) +
  labs(
    title = "Monthly Plot per Year",
    x = "Month",
    y = "Passengers",
    color = "Year"
  ) +
  theme_minimal()
ggsave("monthly_plot.png", plot = p2, width = 9, height = 5, dpi = 300)

#------Trend and Seasonality Test-------
library(Kendall)
library(seastests)

MannKendall(x)
#tau = 0.683 > 0, increasing trend
#p-value =< 2.22e-16 < 0.05, significant trend

kw(x,freq=12)
#p-value = 6.338824e-10 < 0.05, seasonality

#------Check Decomp type------
cma4 <- stats::filter(x, sides=2, rep(1/4)/4)
summary(lm(abs(x-cma4)~cma4))
#beta_null = 4.251e-11 != 0, multiplicative

#------Decomposition-------
decomp <- decompose(x, type = "multiplicative")

decomp_df <- data.frame(
  time = time(x),
  Observed = as.numeric(x),
  Trend = decomp$trend,
  Seasonal = decomp$seasonal,
  Random = decomp$random
)

decomp_long <- decomp_df %>%
  pivot_longer(cols = -time, names_to = "Component", values_to = "Value")

p_decomp <- ggplot(decomp_long, aes(x = time, y = Value)) +
  geom_line(color = "black", linewidth = 0.8, na.rm = TRUE) +
  facet_wrap(~Component, ncol = 1, scales = "free_y") +
  labs(
    title = "Multiplicative Decomposition of Monthly Airline Passengers",
    x = "Year",
    y = ""
  ) +
  theme_minimal()

ggsave("decomposition_multiplicative.png", plot = p_decomp, width = 9, height = 7, dpi = 300)



#------Stationarity Test-------
library(tseries)
library(FinTS)

ArchTest(x)
#p-value =2.2e-16 < 0.05, heteroskedastic, nonstationary w.r.t. variance

adf.test(x)
#p-value = 0.9818 > 0.05, nonstationary

pp.test(x)
#p-value = 0.8456 > 0.05, nonstationary

kpss.test(x)
#p-value = 0.01 < 0.05, nonstationary

#------Treatment------
log_x <- log(x)
diff_x <- diff(log_x)

ArchTest(diff_x)
#p-value =1.556e-4 < 0.05, heteroskedastic, nonstationary w.r.t. variance

adf.test(diff_x)
#p-value = 0.01 < 0.05, stationary

pp.test(diff_x)
#p-value = 0.01 > 0.05, stationary

kpss.test(diff_x)
#p-value = 0.1 > 0.05, stationary