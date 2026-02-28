rm(list = ls())


data<-read.csv("G:/论文/数据/R语言绘图/log2FC柱状图/TCvsHC/TCvsHC.csv",header = TRUE)
library(ggplot2)
library(dplyr) 


# 加载必要的包
library(ggplot2)
library(dplyr)
library(extrafont) 








data <- data %>%
  mutate(
    group = ifelse(log2FC >= 0, "Positive", "Negative"),
    sort_value = ifelse(log2FC >= 0, log2FC, -log2FC),
    display_label = ifelse(log2FC >= 0, 
                           sprintf("%.2f", log2FC), 
                           sprintf("%.2f", -log2FC)),
    label_pos = ifelse(log2FC >= 0, log2FC + 0.3, log2FC - 0.3),
    hjust = ifelse(log2FC >= 0, 0, 1)
  ) %>%
  group_by(group) %>%
  arrange(desc(sort_value), .by_group = TRUE) %>%
  ungroup() %>%
  mutate(overall_rank = ifelse(group == "Positive", 1, 2)) %>%
  arrange(overall_rank, desc(sort_value)) %>%
  mutate(Microbe = factor(Microbe, levels = rev(Microbe)))

academic_HC <- "#EF7C20"
academic_TC <- "#2171A9"   

p <- ggplot(data, aes(x = log2FC, 
                      y = Microbe,
                      fill = log2FC > 0)) +
  geom_col(color = "black", width = 0.7) +
  geom_text(aes(x = label_pos, label = display_label, hjust = hjust),
            size = 3.5, color = "black", fontface = "bold", family = "Arial") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  scale_fill_manual(values = c("FALSE" = academic_HC, "TRUE" = academic_TC), 
                    guide = "none") +
  labs(x = expression(log[2]("Fold Change")),
       y = NULL,
       title = "HC vs TC") +
  theme_classic() +
  theme(

    text = element_text(family = "Arial"),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    axis.text.y = element_text(face = "italic", size = 10, color = "black"),
    axis.text.x = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 11, color = "black")
  )


print(p)


ggsave("TC vs HC.pdf", plot = p, width = 10, height = 8, device = cairo_pdf)
# ggsave("TC vs HC_Barplot.png", plot = p, width = 10, height = 8, dpi = 300, type = "cairo")
