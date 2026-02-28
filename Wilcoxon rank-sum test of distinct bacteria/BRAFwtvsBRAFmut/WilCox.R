rm(list=ls())

local({r<-getOption("repos")
r["CRAN"]<-"https://mirrors.ustc.edu.cn/CRAN/"
options(repos=r)})

install.packages("writexl")
install.packages("effsize")



# 加载所需的包
library(readxl)
library(dplyr)
setwd("G:/论文/数据/R语言绘图/微生物Wilcox检测/BRAFwtvsBRAFmut")

data <- read.csv("treat2.genus.reabundance.csv")
data <- as.data.frame(data)

head(data)
str(data)


group <- read_xlsx("group.xlsx")


rownames(data) <- data[,1]
data <- data[,-1]


data_t <- as.data.frame(t(data))

data_t$Group <- group


results <- list()

for (microbe in colnames(data_t)[-ncol(data_t)]) {

  BRAFwt_data <- data_t[data_t$Group == "BRAFwt", microbe]
  BRAFmut_data <- data_t[data_t$Group == "BRAFmut", microbe]
  

  test_result <- wilcox.test(BRAFwt_data, BRAFmut_data, exact = FALSE)
  

  library(effsize)
  cliff_delta <- cliff.delta(BRAFwt_data, BRAFmut_data)
  

  results[[microbe]] <- data.frame(
    Microbe = microbe,
    p_value = test_result$p.value,
    statistic = test_result$statistic,
    cliff_delta = cliff_delta$estimate,
    magnitude = as.character(cliff_delta$magnitude)
  )
}


result_df <- do.call(rbind, results)
rownames(result_df) <- NULL


result_df$adj_p_value <- p.adjust(result_df$p_value, method = "fdr")

result_df <- result_df[order(result_df$p_value), ]


significant_results <- result_df[result_df$adj_p_value < 0.05, ]
head(significant_results)


write.csv(result_df, "wilcoxon_test_results.csv", row.names = FALSE)
write.csv(significant_results, "significant_wilcoxon_results.csv", row.names = FALSE)



cat("总微生物数量:", nrow(result_df), "\n")
cat("显著差异微生物数量 (FDR < 0.05):", nrow(significant_results), "\n")
cat("最小p值:", min(result_df$p_value), "\n")