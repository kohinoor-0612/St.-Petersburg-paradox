prob <- 0.5
reward <- 2

#聖彼得堡悖論
#sample_100_avg的分布不會是常態分布


#玩一輪 丟硬幣直到丟出反面 每丟出一個正面把本金加倍
sample_game <- function(prob = 0.5, reward = 2, principal = 1) {
  
  money <- principal
  success_count <- 0
  
  repeat {
    
    # 丟一次硬幣
    success <- runif(1) < prob
    
    # 失敗就停止
    if (!success) break
    
    # 成功則乘上 reward
    money <- money * reward
    success_count <- success_count + 1
  }
  
  return(list(
    final_money = money,
    success_count = success_count
  ))
}


#玩100輪 對總報酬取平均 把這當作課金一單 
sample_100_avg <- function(){
  results <- replicate(
  100,
  sample_game(prob = 0.5, reward = 2)$final_money
)  
  
  return(mean(results))
}


#玩100輪 對成功次數取平均 把這當作課金一單 
sample_100_sucess_avg <- function(){
  results <- replicate(
    100,
    sample_game(prob = 0.5, reward = 2)$success_count
  )  
  
  return(mean(results))
}




# 課金1000單
avg_sucess_results <- replicate(
  1000,
  sample_100_sucess_avg()
)

# 畫直方圖
hist(
  avg_sucess_results,
  breaks = 50,
  main = "sample_100_sucess_avg() 的分布",
  xlab = "平均成功次數",
  col = "skyblue",
  border = "white"
)

# 顯示平均值
abline(v = mean(avg_sucess_results), col = "red", lwd = 2)




# 課金1000單
avg_results <- replicate(
  1000,
  sample_100_avg()
)

# 畫直方圖
hist(
  avg_results,
  breaks = 50,
  main = "sample_100_avg() 的分布",
  xlab = "平均報酬",
  col = "skyblue",
  border = "white"
)

# 顯示平均值
abline(v = mean(avg_results), col = "red", lwd = 2)
