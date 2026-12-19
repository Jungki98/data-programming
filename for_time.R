rm(list=ls())
data <- read.csv("C:/Users/wjdrl/Downloads/data_pj.csv", stringsAsFactors = FALSE)

# 외국인 승객 데이터 추출
for_data <- subset(data, 승객유형 == "외국인")
# 시간대 열 선택
time_columns <- grep("시간대", colnames(for_data), value = TRUE)

# 시간대별 전체 승객수 합계 계산
total_passengers <- colSums(for_data[, time_columns])

# 시간대별 승객 비율 계산
passenger_ratios <- total_passengers / sum(total_passengers)
# 그래프 그리기
plot(1:length(time_columns), passenger_ratios, type = "o", pch = 16, lwd = 2,
     xaxt = "n", xlab = "시간대", ylab = "승객 비율",
     main = "전체 역 외국인 승객 시간대별 비율")
axis(1, at = 1:length(time_columns), labels = time_columns, las = 2)

for_data1 <- subset(for_data, 역명 == "명동")  # 명동 외국인 데이터
for_data2 <- subset(for_data, 역명 == "홍대입구")  # 홍대입구 외국인 데이터
for_data3 <- subset(for_data, 역명 == "동대문역사문화공원(DDP)")  # DDP 외국인 데이터
for_data4 <- subset(for_data, 역명 == "을지로입구")  # 을지로입구 외국인 데이터
for_data5 <- subset(for_data, 역명 == "서울역")  # 서울역 외국인 데이터
# 비율 계산 함수
calculate_ratios <- function(station_data) {
  total_counts <- colSums(station_data[, time_columns], na.rm = TRUE)
  if (sum(total_counts) > 0) {
    return(total_counts / sum(total_counts))
  } else {
    return(rep(NA, length(time_columns)))
  }
}

# 각 역별 시간대 비율 계산
ratios1 <- calculate_ratios(for_data1)
ratios2 <- calculate_ratios(for_data2)
ratios3 <- calculate_ratios(for_data3)
ratios4 <- calculate_ratios(for_data4)
ratios5 <- calculate_ratios(for_data5)
# 색상 설정
plot_colors <- c("red", "blue", "green", "purple", "yellow")

# 빈 그래프 생성
plot(1:length(time_columns), ratios1, type = "n", 
     ylim = c(0, max(c(ratios1, ratios2, ratios3, ratios4, ratios5), na.rm = TRUE)),
     xaxt = "n", xlab = "시간대", ylab = "승객 비율",
     main = "외국인 승객 시간대별 비율 비교")
axis(1, at = 1:length(time_columns), labels = time_columns, las = 2)

# 각 역 데이터 그리기
lines(1:length(time_columns), ratios1, col = plot_colors[1], lwd = 2)
points(1:length(time_columns), ratios1, col = plot_colors[1], pch = 16)

lines(1:length(time_columns), ratios2, col = plot_colors[2], lwd = 2)
points(1:length(time_columns), ratios2, col = plot_colors[2], pch = 16)

lines(1:length(time_columns), ratios3, col = plot_colors[3], lwd = 2)
points(1:length(time_columns), ratios3, col = plot_colors[3], pch = 16)

lines(1:length(time_columns), ratios4, col = plot_colors[4], lwd = 2)
points(1:length(time_columns), ratios4, col = plot_colors[4], pch = 16)

lines(1:length(time_columns), ratios5, col = plot_colors[5], lwd = 2)
points(1:length(time_columns), ratios5, col = plot_colors[5], pch = 16)
# 범례 추가
legend("topright", legend = c("명동", "홍대입구", "DDP", "을지로입구", "서울역"), 
       col = plot_colors, lty = 1, pch = 16, bty = "n")