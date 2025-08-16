library(dplyr)
library(lubridate)


e_qra<- read.csv("D:/Personal/study/CS/PythonSeminar/github/DS3/finaltest/qra_q50.csv")


daily_avg_q50 <- e_qra %>%
  mutate(date = as.Date(DateTime)) %>%
  group_by(date) %>%
  summarise(daily_avg_price = mean(q50, na.rm = TRUE)) %>%
  arrange(date)

head(daily_avg_q50)
write.csv(daily_avg_q50,"D:/Personal/study/CS/PythonSeminar/github/Stock/step2_qraEp/daily_avg_q50.csv")

