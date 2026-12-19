rm(list=ls())
# 데이터 읽기
data <- read.csv("C:/Users/wjdrl/Downloads/data_pj.csv", stringsAsFactors = FALSE)

# 외국인 승객 데이터 추출
for_data <- subset(data, 승객유형 == "외국인")

# 을지로입구원역 데이터 필터링
for_data1 <- subset(for_data, 역명 == "명동")

# 요일별로 시간대 데이터 합계 계산
time_columns <- grep("시간대", names(for_data1), value = TRUE)  # 시간대 열만 선택
weekday_time_data <- aggregate(for_data1[, time_columns], by = list(for_data1$요일), FUN = sum)

# 열 이름 수정
colnames(weekday_time_data)[1] <- "요일"

# 데이터를 긴 형식으로 변환
weekday_time_data_long <- data.frame(
  시간대 = rep(time_columns, each = nrow(weekday_time_data)),
  요일 = rep(weekday_time_data$요일, times = length(time_columns)),
  승하차수 = as.vector(as.matrix(weekday_time_data[,-1]))
)

# 요일 순서를 사용자 정의 (월요일부터 일요일 순서로 설정)
weekday_time_data_long$요일 <- factor(
  weekday_time_data_long$요일, 
  levels = c("월요일", "화요일", "수요일", "목요일", "금요일", "토요일", "일요일")
)

# ggplot2로 그래프 생성
library(ggplot2)

ggplot(weekday_time_data_long, aes(x = 시간대, y = 승하차수, color = 요일, group = 요일)) +
  geom_line(size = 1) +
  geom_point() +
  theme_minimal() +
  labs(
    title = "명동역 요일별 외국인 승하차 시간대 그래프",
    x = "시간대",
    y = "승하차 수",
    color = "요일"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))