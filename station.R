rm(list=ls())
tot_data <- read.csv("C:/Users/wjdrl/Downloads/data_pj.csv")
st_data <- subset(tot_data, 승객유형 == "청소년")  # 청소년 데이터
for_data <- subset(tot_data, 승객유형 == "외국인") # 외국인 데이터
pre_data <- subset(tot_data, 승객유형 == "우대권") # 우대권 데이터

library(ggplot2)
# 총승객수 열 생성
st_data$총승객수 <- rowSums(st_data[, 8:ncol(st_data)], na.rm = TRUE)
for_data$총승객수 <- rowSums(for_data[, 8:ncol(for_data)], na.rm = TRUE)
pre_data$총승객수 <- rowSums(pre_data[, 8:ncol(pre_data)], na.rm = TRUE)

# 청소년 데이터 분석
st_summary <- aggregate(총승객수 ~ 역명, data = st_data, sum)  # 역별 총승객수 집계
st_mean <- mean(st_summary$총승객수)                           # 전체 평균 계산
st_summary$평균대비비율 <- st_summary$총승객수 / st_mean        # 평균 대비 비율 계산
st_above_avg <- subset(st_summary, 평균대비비율 > 2)           # 평균 대비 2배이상 역 필터링

# 외국인 데이터 분석
for_summary <- aggregate(총승객수 ~ 역명, data = for_data, sum)  # 역별 총승객수 집계
for_mean <- mean(for_summary$총승객수)                           # 전체 평균 계산
for_summary$평균대비비율 <- for_summary$총승객수 / for_mean        # 평균 대비 비율 계산
for_above_avg <- subset(for_summary, 평균대비비율 > 1.5)           # 평균 대비 1.5배이상 역 필터링

# 우대권 데이터 분석
pre_summary <- aggregate(총승객수 ~ 역명, data = pre_data, sum)  # 역별 총승객수 집계
pre_mean <- mean(pre_summary$총승객수)                           # 전체 평균 계산
pre_summary$평균대비비율 <- pre_summary$총승객수 / pre_mean        # 평균 대비 비율 계산
pre_above_avg <- subset(pre_summary, 평균대비비율 > 1.5)           # 평균 대비 1.5배이상 역 필터링

# 청소년 시각화
ggplot(st_above_avg, aes(x = reorder(역명, -평균대비비율), y = 평균대비비율 * 1.5)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(title = "청소년 승객 평균 대비 높은 역", x = "역명", y = "평균 대비 비율") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

# 외국인 시각화
ggplot(for_above_avg, aes(x = reorder(역명, -평균대비비율), y = 평균대비비율 * 1.5)) +
  geom_bar(stat = "identity", fill = "lightgreen") +
  labs(title = "외국인 승객 평균 대비 높은 역", x = "역명", y = "평균 대비 비율") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

# 우대권 시각화
ggplot(pre_above_avg, aes(x = reorder(역명, -평균대비비율), y = 평균대비비율 * 1.5)) +
  geom_bar(stat = "identity", fill = "pink") +
  labs(title = "우대권 승객 평균 대비 높은 역", x = "역명", y = "평균 대비 비율") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
