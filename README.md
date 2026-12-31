# 1. 資料來源：本次使用資料來源於TriNetx
# 2. 研究目的：研究2個cohort 的受限平均存活時間（Restricted Mean Survival Time, RMST）的差異
# 3. 分析：
    (1)匯入資料
    (2)載入套件
    (3)檢查資料缺失並進行填補
    (4)計算兩個cohort的RMST並比較差異
    (5)繪製出存活率差異的折線圖

# 4.R的程式碼：(編寫過程有使用Chapgpt)


1. Load packages

library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)


2. Import TriNetX KM Graph

km <- read.csv(
  file.choose(), ##跳出視窗，手動點選要匯入的檔案
  check.names = FALSE  ##不要自動修改原始的欄位名稱
)

names(km) <- c(
  "time",
  "s1", "l1", "u1",
  "s2", "l2", "u2"
)


3. Data cleaning


km <- km %>%
  mutate(across(everything(), as.numeric)) %>%  ##所有欄位全部強制轉換成純數字格
  arrange(time) %>%  ##將整份資料表依照時間欄位由小到大排序
  fill(         ##遇到NA將上一行的數值拉下來填補
    s1, l1, u1,
    s2, l2, u2,
    .direction = "down"
  )


head(km) #查看前六筆資料
summary(km) #描述性統計
colSums(is.na(km)) #檢查缺漏值



4. Annual Survival Rate Comparison
year_points <- data.frame(
  Year = c("1 Year", "2 Years", "3 Years", "4 Years"),
  time = c(365, 730, 1095, 1461)
)


annual_survival <- year_points %>%
  left_join(km, by = "time") %>%
  mutate(
    Cohort1_Survival = s1 * 100,
    Cohort2_Survival = s2 * 100,
    
    Survival_Difference =
      (s1 - s2) * 100,
    
    Cohort1_95CI = sprintf(
      "%.2f–%.2f%%", l1 * 100, u1 * 100
    ),
    
    Cohort2_95CI = sprintf(
      "%.2f–%.2f%%", l2 * 100, u2 * 100
    )
  ) %>%
  
  mutate(  
    across(
      c(Cohort1_Survival,
        Cohort2_Survival,
        Survival_Difference),
      ~ round(.x, 2)
    )
  ) %>%
  
  select(   
    Year,
    Time_Days = time,  
    Cohort1_Survival,
    Cohort1_95CI,
    Cohort2_Survival,
    Cohort2_95CI,
    Survival_Difference
  )


print(annual_survival)



5. RMST Calculation

calculate_rmst <- function(time, survival, tau) {
  
  df <- data.frame(
    time = time,
    survival = survival
  ) %>%
    filter(
      !is.na(time),
      !is.na(survival),
      time >= 0,
      time <= tau
    ) %>%
    arrange(time)
  
  if (nrow(df) == 0) {
    stop("No valid survival data.")
  }
  

  if (df$time[1] > 0) {
    
    df <- bind_rows(
      data.frame(time = 0, survival = 1),
      df
    )
    
  } else {
    
    df$survival[1] <- 1
    
  }
  

  if (tail(df$time, 1) < tau) {
    
    df <- bind_rows(
      df,
      data.frame(
        time = tau,
        survival = tail(df$survival, 1)
      )
    )
    
  }

  rmst <- sum(
    head(df$survival, -1) *
      diff(df$time)
  )
  
  return(rmst)
}



6. Calculate RMST for Both Cohorts



tau <- max(km$time, na.rm = TRUE)


rmst_1 <- calculate_rmst(
  km$time,
  km$s1,
  tau
)

rmst_2 <- calculate_rmst(
  km$time,
  km$s2,
  tau
)


rmst_result <- data.frame(
  Group = c("Cohort 1", "Cohort 2"),
  RMST_Days = c(rmst_1, rmst_2)
)


rmst_difference <- rmst_1 - rmst_2

print(rmst_result)

cat(
  "\nRMST Difference:",
  round(rmst_difference, 2),
  "days\n"
)

cat(
  "\nFollow-up period:",
  tau,
  "days\n"
)



7. Survival Difference Curve


difference_data <- km %>%
  mutate(
    Survival_Difference = (s1 - s2) * 100
  ) %>%
  filter(
    !is.na(time),
    !is.na(Survival_Difference)
  )

ggplot(
  difference_data,
  aes(
    x = time,
    y = Survival_Difference
  )
) +
  
  geom_step(
    linewidth = 0.8,
    direction = "hv"
  ) +
  

  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  labs(
    title = "Survival Difference Curve",
    subtitle = "Cohort 1 - Cohort 2",
    x = "Follow-up Time (Days)",
    y = "Survival Difference (Percentage Points)"
  ) +
  
  scale_y_continuous(
    labels = label_number(accuracy = 0.1)
  ) +
  
  theme_classic()




