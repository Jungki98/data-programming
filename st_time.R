# 시간대 열 선택
time_columns <- grep("시간대", colnames(st_data), value = TRUE)

# 시간대별 전체 승객수 합계 계산
total_passengers <- colSums(st_data[, time_columns])

# 시간대별 승객 비율 계산
passenger_ratios <- total_passengers / sum(total_passengers)
# 그래프 그리기
plot(1:length(time_columns), passenger_ratios, type = "o", pch = 16, lwd = 2,
     xaxt = "n", xlab = "시간대", ylab = "승객 비율",
     main = "전체 역 청소년 승객 시간대별 비율")
axis(1, at = 1:length(time_columns), labels = time_columns, las = 2)

st_data1 <- subset(st_data, 역명 == "홍대입구")  # 홍대입구 청소년 데이터
st_data2 <- subset(st_data, 역명 == "잠실(송파구청)")  # 잠실 청소년 데이터
st_data3 <- subset(st_data, 역명 == "노원")  # 노원 청소년 데이터
st_data4 <- subset(st_data, 역명 == "강남")  # 강남 청소년 데이터
# 시간대 열 선택
time_columns <- grep("시간대", colnames(st_data), value = TRUE)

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
ratios1 <- calculate_ratios(st_data1)
ratios2 <- calculate_ratios(st_data2)
ratios3 <- calculate_ratios(st_data3)
ratios4 <- calculate_ratios(st_data4)
# 색상 설정
plot_colors <- c("red", "blue", "green", "purple")

# 빈 그래프 생성
plot(1:length(time_columns), ratios1, type = "n", 
     ylim = c(0, max(c(ratios1, ratios2, ratios3, ratios4), na.rm = TRUE)),
     xaxt = "n", xlab = "시간대", ylab = "승객 비율",
     main = "청소년 승객 시간대별 비율 비교")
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

# 범례 추가
legend("topright", legend = c("홍대입구", "잠실", "노원", "강남"), 
       col = plot_colors, lty = 1, pch = 16, bty = "n")
