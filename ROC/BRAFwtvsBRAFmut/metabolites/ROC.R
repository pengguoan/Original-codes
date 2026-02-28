rm(list=ls())

#local({r<-getOption("repos")
#r["CRAN"]<-"https://mirrors.ustc.edu.cn/CRAN/"
#options(repos=r)})

setwd("G:/论文/数据/R语言绘图/ROC曲线/BRAFwtvsBRAFmut/代谢组/1")


#install.packages("readxl")   
#install.packages("randomForest") 
#install.packages("pROC")    
#install.packages("caret")   
#install.packages("dplyr")   


library(readxl)
library(randomForest)
library(pROC)
library(caret)
library(dplyr)


data <- read_excel("Metabonomics(BRAFwtvsBRAFmut).xlsx", col_names = TRUE)


dim(data)
head(data[, 1:5]) 


df_all <- as.data.frame(t(data[-1]))        
colnames(df_all) <- data[[1]]                
df_all[] <- lapply(df_all, as.numeric)        


df_all$Group <- factor(c(rep("BRAFwt", 28), rep("BRAFmut", 42)), levels = c("BRAFwt", "BRAFmut"))


str(df_all[, 1:5])
table(df_all$Group)


set.seed(123)
n_folds <- 10
folds <- createFolds(df_all$Group, k = n_folds, list = TRUE, returnTrain = TRUE)


k_values <- c(14,15,16,17,18,19,20,21,22,23,24)


results_summary <- data.frame()

for (k in k_values) {
  cat("\n========== Evaluating k =", k, "==========\n")
  
  fold_auc <- numeric(n_folds)
  fold_sens <- numeric(n_folds)
  fold_spec <- numeric(n_folds)

  selected_features_per_fold <- list()
  

  all_obs <- c()
  all_pred <- c()
  
  for (i in 1:n_folds) {
    train_idx <- folds[[i]]
    test_idx <- setdiff(1:nrow(df_all), train_idx)
    
    train_data <- df_all[train_idx, ]
    test_data <- df_all[test_idx, ]
    

    metabolites <- setdiff(names(train_data), "Group")
    p_values <- sapply(metabolites, function(m) {
      t.test(train_data[[m]] ~ train_data$Group, var.equal = FALSE)$p.value
    })
    selected <- names(sort(p_values)[1:k])
    

    selected_features_per_fold[[i]] <- selected
    

    train_x <- train_data[, selected, drop = FALSE]
    train_y <- train_data$Group
    test_x <- test_data[, selected, drop = FALSE]
    test_y <- test_data$Group
    

    rf <- randomForest(x = train_x, y = train_y, ntree = 500)
    

    pred_prob <- predict(rf, test_x, type = "prob")[, "BRAFmut"]
    pred_class <- predict(rf, test_x)
    

    all_obs <- c(all_obs, as.character(test_y))
    all_pred <- c(all_pred, pred_prob)
    

    roc_fold <- roc(test_y, pred_prob, direction = "<", levels = c("BRAFwt", "BRAFmut"))
    fold_auc[i] <- auc(roc_fold)
    
 
    cm <- confusionMatrix(as.factor(pred_class), test_y, positive = "BRAFmut")
    fold_sens[i] <- cm$byClass["Sensitivity"]
    fold_spec[i] <- cm$byClass["Specificity"]
  }
  

  mean_auc <- mean(fold_auc)
  ci_auc <- quantile(fold_auc, probs = c(0.025, 0.975))
  mean_sens <- mean(fold_sens)
  ci_sens <- quantile(fold_sens, probs = c(0.025, 0.975))
  mean_spec <- mean(fold_spec)
  ci_spec <- quantile(fold_spec, probs = c(0.025, 0.975))
  
  results_summary <- rbind(results_summary, data.frame(
    k = k,
    AUC_mean = mean_auc,
    AUC_lower = ci_auc[1],
    AUC_upper = ci_auc[2],
    Sensitivity_mean = mean_sens,
    Sensitivity_lower = ci_sens[1],
    Sensitivity_upper = ci_sens[2],
    Specificity_mean = mean_spec,
    Specificity_lower = ci_spec[1],
    Specificity_upper = ci_spec[2],
    Youden_index = mean_sens+mean_spec-1
  ))
  

  all_selected <- unlist(selected_features_per_fold)

  feature_freq <- sort(table(all_selected), decreasing = TRUE)
  cat("\nFeature selection frequency for k =", k, ":\n")
  print(feature_freq)
  

  roc_all <- roc(response = factor(all_obs, levels = c("BRAFwt", "BRAFmut")), 
                 predictor = all_pred, 
                 levels = c("BRAFwt", "BRAFmut"), 
                 direction = "<")
  auc_all <- auc(roc_all)
  ci_all <- ci.auc(roc_all, method = "bootstrap")
  

  pdf_filename <- paste0("ROC_k", k, ".pdf")
  pdf(pdf_filename, width = 6, height = 6)
  plot(roc_all,
       main = paste0("ROC Curve (k = ", k, " features)\nAUC = ", round(auc_all, 3)),
       col = "#1c61b6",
       lwd = 3,
       legacy.axes = TRUE,
       xlab = "False Positive Rate (1 - Specificity)",
       ylab = "True Positive Rate (Sensitivity)")
  text(x = 0.6, y = 0.3, 
       labels = paste0("AUC: ", round(auc_all, 3), "\n",
                       "95% CI: (", round(ci_all[1], 3), ", ", round(ci_all[2], 3), ")"),
       col = "black", cex = 1.0, font = 2)
  dev.off()
  
  cat("\nROC curve saved as:", pdf_filename, "\n")
}


print(results_summary)

library(ggplot2)
ggplot(results_summary, aes(x = k, y = AUC_mean)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = AUC_lower, ymax = AUC_upper), width = 1) +
  labs(title = "AUC vs Number of Selected Features",
       x = "Number of features (k)", y = "Mean AUC with 95% CI") +
  theme_minimal()
ggsave("AUC_vs_k.pdf", width = 6, height = 4)