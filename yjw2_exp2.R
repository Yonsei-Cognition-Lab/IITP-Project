#YJW EXP2 20250826
# Ready!
# get ready
rm(list=ls())
set.seed(4228) # for replication

# load packages 
pacman::p_load(tidyverse, emmeans, knitr, papaja, psych, dplyr, afex, readr, ggpubr, rstatix, ggsci, psycho,
               rstanarm, bayestestR, brms, glmm, trimr, sysfonts, showtext)
options(knitr.kable.NA = '') # hide NA with knitr function

#Pr=============================================================================
#load filelist
getwd()
basedir <- "C:/Users/yoongeol/Desktop/experiment/YJW2 data/Pr"
setwd(basedir)
subj_file <- list.files(basedir)
#combine files 
Rawdata <- data.frame()
for (file in subj_file){
  readData <- read.csv(file)
  Rawdata <- rbind(Rawdata, readData)
}
rm(readData)

yjw2_pr2 <- Rawdata 
yjw2_pr2 <- yjw2_pr2 %>% group_by(ID, cond) %>% summarise(Corr = mean(ox)) %>% ungroup()
yjw2_pr2$Condition = factor(yjw2_pr2$cond, levels = c(0,1,2,3,4),
                           labels = c("Target","Match","Mismatch",
                                      "Dist1","Dist2", "Baseline"))
mean(yjw2_pr2$Corr) #overall accuracy
print(yjw2_pr2 %>% group_by(ID, Condition) %>% summarise(Corr = mean(Corr)), n = 100)

#Visualization
ggbarplot(yjw2_pr2, x = "Condition", y = "Corr", fill = "Condition",
          order = c("Target","Match","Mismatch","Dist1","Dist2", "Baseline"), 
          size = 0.8, ylim = c(0.8, 1),
          bar.width = 0.8, add = "mean_ci") + xlab('Condition') + ylab('Proportion Correct')+
  scale_fill_manual(breaks = c("Target","Match","Mismatch","Dist1","Dist2", "Baseline"), 
                     values = c("#CED6A2","#E1D4A2","#C2DDAF","#ABDEBD","#98E0D0")) +
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False"
  ) +labs(fill = NULL)


#exp============================================================================
#load filelist
getwd()
basedir <- "/Users/juyeonjoe/Downloads/Ex"
setwd(basedir)
subj_file <- list.files(basedir)

#combine files 
Rawdata <- data.frame()
for (file in subj_file){
  readData <- read.csv(file)
  Rawdata <- rbind(Rawdata, readData)}
Rawdata <- Rawdata
rm(readData)
yjw2_ex2_raw <- Rawdata %>% select(ID, Block, cond, image, ox, RT)
table(yjw2_ex2_raw$ID)

yjw2_ex2 <- yjw2_ex2_raw %>% group_by(ID,Block, cond) %>% summarise(Corr = mean(ox), Rt = mean(RT)) %>% 
  ungroup()

yjw2_ex2$Condition = factor(yjw2_ex2$cond, levels = c(0,1,2,3,4,5),
                           labels = c("Target","Match","Mismatch",
                                      "Dist1","Dist2", "Baseline"))
mean(yjw2_ex2$Corr) #overall accuracy
print(yjw2_ex2 %>% group_by(ID, Condition) %>% summarise(Corr = mean(Corr)), n = 100)

yjw2_ex2 %>%  group_by(ID, Condition) %>% filter(Corr < 0.50)

yjw2_ex2 <- yjw2_ex2 %>% filter(ID != 3)

# visualization
ggbarplot(yjw2_ex2, x = "Condition", y = "Corr", color = "black", fill = "Condition",
          order = c("Match","Target","Mismatch","Dist1","Dist2", "Baseline"),
          size = 0.8, bar.width = 0.8, add = "mean_ci") + xlab('Condition') + ylab('Proportion Correct') + 
  scale_fill_manual(breaks = c("Target","Match","Mismatch","Dist1","Dist2", "Baseline"), 
                    values = c("#CED6A2","#E1D4A2","#C2DDAF","#ABDEBD","#98E0D0","grey")) +
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = "False") +labs(fill = NULL)


# miss
yjw2_ex2_miss <- yjw2_ex2_raw %>% filter(cond == 0 & ox == 0) %>% select(ID, Block, image)
#fasle alarm
yjw2_ex2_fa <- yjw2_ex2_raw %>% filter(cond != 0 & ox == 0) %>% select(ID, Block,cond, image)

yjw2_test_images <- yjw2_ex2_raw %>% filter(ox == 1) %>% select(image,ID)

#test============================================================================
#load filelist
basedir <- "/Users/juyeonjoe/Downloads/Test"
setwd(basedir)
subj_file <- list.files(basedir)

#combine files 
Rawdata <- data.frame()
for (file in subj_file){
  readData <- read.csv(file)
  Rawdata <- rbind(Rawdata, readData)
}
Rawdata <- Rawdata %>% filter(RT > 0.5)
rm(readData)
yjw2_test2_raw <- Rawdata %>% select(ID, Block, cond, ox, RT)
yjw2_test2 <- yjw2_test2_raw %>% group_by(ID,Block, cond) %>% 
  summarise(Corr = mean(ox), Rt = mean(RT)) %>% ungroup()

yjw2_test2$Condition = factor(yjw2_test2$cond, levels = c(0,1,2,3,4,5),
                            labels = c("Target","Match","Mismatch",
                                       "Dist1","Dist2", "Baseline"))

yjw2_test2 <- yjw2_test2 %>% filter(ID != 3)

#Visualization
ggbarplot(yjw2_test2, x = "Condition", y = "Corr", fill = "Condition", color = "black",
          order = c("Match","Target","Mismatch","Dist1","Dist2", "Baseline"), 
          size = 0.5,position = position_dodge(0.8),
          bar.width = 0.8, add = "mean_ci") + xlab('Condition') + ylab('Proportion Correct')+
  scale_fill_manual(breaks = c("Target","Match","Mismatch","Dist1","Dist2", "Baseline"), 
                    values = c("#CED6A2","#E1D4A2","#C2DDAF","#ABDEBD","#98E0D0","grey")) +
  theme(
    plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank(),
    legend.position = 'False') +labs(fill = NULL)
