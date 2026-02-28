rm(list=ls())

local({r<-getOption("repos")
r["CRAN"]<-"https://mirrors.ustc.edu.cn/CRAN/"
options(repos=r)})

setwd("G:/论文/数据/R语言绘图/α多样性/BRAFwt vs BRAFmut/ACE")

data <- read.csv("treat2.alpha_diversity.csv", header = TRUE)

head(data)
str(data)

data$Group <- factor(data$Group, levels = c("BRAFwt", "BRAFmut"))

library(ggplot2)
library(ggpubr)  


theme_set(theme_classic(base_family = "Arial") +
            theme(
              plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
              axis.title = element_text(size = 14, face = "bold"),
              axis.text = element_text(size = 12),
              axis.line = element_line(color = "black", linewidth = 0.5),
              axis.ticks = element_line(color = "black", linewidth = 0.5),
              legend.position = "none",
              panel.background = element_rect(fill = "white"),
              plot.background = element_rect(fill = "white")
            ))

if (Sys.info()["sysname"] == "Windows") {
  library(extrafont)

  loadfonts(device = "win") 
}


wilcox_test <- wilcox.test(ACE ~ Group, data = data)
p_value <- wilcox_test$p.value


p<-ggplot(data, aes(x = Group, y = ACE, fill = Group)) +
  geom_violin(trim = FALSE, alpha = 0.7, width = 0.8) +
  geom_boxplot(width = 0.15, fill = "white", alpha = 0.9, 
               outlier.shape = NA, color = "black") +
  geom_jitter(width = 0.15, alpha = 0.6, size = 1.5, color = "black") +
  scale_fill_manual(values = c("BRAFwt" = "#71C7D5", "BRAFmut" = "#CE1B3A")) +
  
  theme_classic() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.line = element_line(color = "black", linewidth = 0.5),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    legend.position = "none",
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white")
  ) +
 
  stat_compare_means(
    method = "t.test",
    comparisons = list(c("BRAFwt", "BRAFmut")),  
    label = "p.format",                
    tip.length = 0.01,                  
    vjust = -0.5,                      
    bracket.size = 0.6,                 
    label.size = 5                     
  ) +
 
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15)))

ggsave("ACE_violin_plot.pdf", 
       plot = p,
       width = 8, 
       height = 6,
       device = cairo_pdf,  
       bg = "white")       

print(p)
