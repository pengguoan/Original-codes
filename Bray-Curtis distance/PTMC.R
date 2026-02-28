rm(list=ls())

local({r<-getOption("repos")
r["CRAN"]<-"https://mirrors.ustc.edu.cn/CRAN/"
options(repos=r)})
install.packages("rstatix")
setwd("G:/论文/数据/R语言绘图/Brady-Curtis")


# install.packages("tidyverse")
# install.packages("ggpubr")
# install.packages("rstatix")


library(tidyverse)   
library(ggpubr)     
library(rstatix)    


dist_matrix <- read.csv("treat1.bray_curtis_dm.csv", row.names = 1, check.names = FALSE) # check.names防止列名被修改


group_info <- read.csv("PTMC_group.csv", header = TRUE, col.names = c("Sample", "Group")) # 确保列名是Sample和Group


dist_df <- dist_matrix %>%
  as.data.frame() %>%
  rownames_to_column(var = "Sample1") %>%
  pivot_longer(
    cols = -Sample1,
    names_to = "Sample2",
    values_to = "Bray_Curtis_Distance"
  )


dist_df_filtered <- dist_df %>%
  filter(Sample1 < Sample2) 


dist_df_with_group <- dist_df_filtered %>%
  left_join(group_info, by = c("Sample1" = "Sample")) %>%
  rename(Group1 = Group) %>%
  left_join(group_info, by = c("Sample2" = "Sample")) %>%
  rename(Group2 = Group)


data_for_plot <- dist_df_with_group %>%
  filter(Group1 == Group2) %>% 
  mutate(Group = Group1) %>%   
  select(Group, Bray_Curtis_Distance) 


head(data_for_plot)


  wilcox_test(Bray_Curtis_Distance ~ Group) %>%
  add_significance() %>%
  add_xy_position(x = "Group") 


print(stat_test)



p <- ggplot(data_for_plot, aes(x = Group, y = Bray_Curtis_Distance, fill = Group)) +
  geom_violin(trim = FALSE, alpha = 0.6, width = 0.8) + 
  geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA) + 
  labs( 
    title = "Bray-Curtis Distance within Groups",
    x = "",
    y = "Bray-Curtis Distance"
  ) +
  theme_classic() + 
  theme(legend.position = "none") 


p_with_pvalue <- p +
  stat_pvalue_manual(
    stat_test,
    label = "p = {p}",
    tip.length = 0.01,
    bracket.nudge.y = 0.05 
  )


print(p_with_pvalue)

ggsave(
  filename = "PTMC-Bray-Curtis距离分析图.pdf", 
  plot = p_with_pvalue,
  width = 10,           
  height = 7,          
  units = "in",         
  dpi = 300,            
  device = "pdf"
)