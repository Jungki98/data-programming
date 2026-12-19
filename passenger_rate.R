# 데이터 로드
data <- read.csv("C:/Users/wjdrl/Downloads/data_pj.csv")

# 승객 유형별 총 승객 수 계산
data$총승객수 <- rowSums(data[, 8:ncol(data)], na.rm = TRUE)  # 8번째 열부터 합산
passenger_summary <- aggregate(총승객수 ~ 승객유형, data = data, sum)

# 퍼센트 계산
total_passengers <- sum(passenger_summary$총승객수)
passenger_summary$퍼센트 <- (passenger_summary$총승객수 / total_passengers) * 100

# 범례용 라벨 생성 및 정렬
passenger_summary <- passenger_summary[order(-passenger_summary$퍼센트), ]  # 퍼센트 기준 내림차순 정렬
passenger_summary$legend_label <- paste0(passenger_summary$승객유형, " (", round(passenger_summary$퍼센트, 1), "%)")

# ggplot2로 파이 차트 생성
library(ggplot2)

ggplot(passenger_summary, aes(x = "", y = 퍼센트, fill = factor(legend_label, levels = passenger_summary$legend_label))) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(round(퍼센트, 1), "%")),
            position = position_stack(vjust = 0.5)) +
  labs(title = "승객 유형별 전체적인 분포", x = NULL, y = NULL, fill = "승객 유형") +
  theme_void() +
  theme(legend.title = element_text(size = 12),
        legend.text = element_text(size = 10)) +
  scale_fill_manual(values = c("yellow", "pink", "steelblue", "purple", "orange","lightgreen"))

