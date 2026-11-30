#YJW EXP 20240612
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
yjw2_pr_raw <- Rawdata 
yjw2_pr <- yjw2_pr_raw %>% group_by(ID,cond) %>% summarise(Corr = mean(ox)) %>% ungroup()
yjw2_pr$Condition = factor(yjw2_pr$cond, levels = c(0,1,2,3,4),
                           labels = c("Target","Match","Mismatch",
                                      "Distractor1","Distractor2"))
yjw2_pr[,"Order"] <- yjw2_pr[,1] %% 2 #counterbalance order column
mean(yjw2_pr$Corr) #overall accuracy
print(yjw2_pr %>% group_by(ID, Condition) %>% summarise(Corr = mean(Corr)), n = 100)
#Visualization
#memory
yjw2_pr$Order <- as.factor(yjw2_pr$Order)
#counterbalance x condition graph
ggline(yjw2_pr, x = "Condition", y = "Corr", color = "Order",
       order = c('Target','Match', 'Mismatch', 'Distractor1', 'Distractor2'), 
       size = 0.8, ylim = c(0.5, 1),
       bar.width = 0.8, add = "mean_ci") + xlab('Condition') + ylab('Proportion Correct')+
  scale_color_manual(breaks = c("0","1"), values = c("red","orange")) +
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
    axis.ticks.x = element_blank()) +labs(fill = NULL)
#condition graph
ggbarplot(yjw2_pr, x = "Condition", y = "Corr", fill = "Condition",
          order = c('Target','Match', 'Mismatch', 'Distractor1', 'Distractor2'), 
          size = 0.8, ylim = c(0.8, 1),
          bar.width = 0.8, add = "mean_ci") + xlab('Condition') + ylab('Proportion Correct')+
  scale_fill_manual(breaks = c('Target','Match', 'Mismatch', 'Distractor1', 'Distractor2'), 
                     values = c("red","orange","skyblue")) +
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
#counterbalance graph
ggbarplot(yjw2_pr, x = "Order", y = "Corr", fill = "Order",
          size = 0.8, ylim = c(0.8, 1),
          bar.width = 0.8, add = "mean_ci") + xlab('Counterbalance') + ylab('Proportion Correct')+
  scale_fill_manual(breaks = c("0","1"), values = c(rgb(),rgb())) +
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

#exp============================================================================
#load filelist
getwd()
basedir <- "C:/Users/yoongeol/Desktop/experiment/YJW2 data/Ex"
setwd(basedir)
subj_file <- list.files(basedir)

#combine files 
Rawdata <- data.frame()
for (file in subj_file){
  readData <- read.csv(file)
  Rawdata <- rbind(Rawdata, readData)
}
Rawdata <- Rawdata
rm(readData)
yjw2_ex_raw <- Rawdata %>% select(ID, Block, cond, image, ox, RT)

yjw2_ex <- yjw2_ex_raw %>% group_by(ID,Block, cond) %>% summarise(Corr = mean(ox), Rt = mean(RT)) %>% ungroup()
yjw2_ex$Condition = factor(yjw2_ex$cond, levels = c(0,1,2,3,4,5),
                           labels = c("Target","Match","Mismatch","Distractor1",
                                      "Distractor2","Baseline"))
mean(yjw2_ex$Corr) #overall accuracy
yjw2_ex_grouped <- yjw2_ex %>% 
  mutate(cond_group = case_when(
    cond == 0 ~ "cond_0",
    cond %in% c(1) ~ "cond_1",
    cond %in% c(2) ~ "cond_2",
    cond %in% c(3) ~ "cond_3",
    cond %in% c(4) ~ "cond_4",
    cond %in% c(5) ~ "cond_5"
  )) %>%
  group_by(cond_group) %>%
  summarise(
    mean_Corr = mean(Corr),
    se_Corr = sd(Corr) / sqrt(n()),
    mean_Rt = mean(Rt),
    se_Rt = sd(Rt) / sqrt(n())
  )

# ID accuracy
print(yjw2_ex %>% group_by(ID) %>% summarise(Corr = mean(Corr)), n = 1000) 
# ID, cond accuracy
print(yjw2_ex %>% group_by(ID, Condition) %>% summarise(Corr = mean(Corr)), n = 1000) 
yjw2_ex[,5] <- yjw2_ex[,5]*1000

#Visualization
yjw2_ex$Block <- as.factor(yjw2_ex$Block)
yjw2_ex$Order <- as.factor(yjw2_ex$Order)
#counterbalance graph
ggbarplot(yjw2_ex, x = "Order", y = "Corr", color = "black", fill = "Order",
          size = 0.8, ylim = c(0.95,1),
          bar.width = 0.8, add = "mean_ci") + xlab('Counterbalance') + ylab('Proportion Correct')+
  scale_fill_manual(breaks = c("0","1"), values = c("red","orange")) +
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
#condition graph
ggbarplot(yjw2_ex, x = "Condition", y = "Corr", color = "black", fill = "Condition",
          size = 0.8, bar.width = 0.8, add = "mean_ci") + xlab('Condition') + 
  ylab('Proportion Correct')+ 
  scale_fill_manual(breaks = c("Target","Match", "Mismatch","Distractor1", "Distractor2","Baseline"), 
                    values = c("red","orange","skyblue","green","grey","black")) +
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
#block  graph
ggline(yjw2_ex, x = "Block", y = "Corr",  size = 0.8, ylim = c(0.95,1),
       bar.width = 0.8, add = "mean_ci") + xlab('Block') + ylab('Proportion Correct')+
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
    axis.ticks.x = element_blank()) +labs(fill = NULL)
#block x condition graph
ggline(yjw2_ex, x = "Block", y = "Corr", color = "Condition", 
          size = 0.8, 
          bar.width = 0.8, add = "mean_ci") + xlab('Block') + ylab('Proportion Correct')+
  scale_color_manual(breaks = c("Target","Match", "Mismatch","Distractor1", "Distractor2","Baseline"), 
                    values = c("red","orange","skyblue","green","grey","black"))+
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
    axis.ticks.x = element_blank()) +labs(fill = NULL)

# miss
yjw2_ex_miss <- yjw2_ex_raw %>% filter(cond == 0 & ox == 0) %>% select(ID, Block, image)
#fasle alarm
yjw2_ex_fa <- yjw2_ex_raw %>% filter(cond != 0 & ox == 0) %>% select(ID, Block,cond, image)
yjw2_test_images <- yjw2_ex_raw %>% filter(ox == 1) %>% select(image,ID)

#test============================================================================
#load filelist
basedir <- "C:/Users/yoongeol/Desktop/experiment/YJW2 data/Test"
setwd(basedir)
subj_file <- list.files(basedir)

#combine files 
Rawdata <- data.frame()
for (file in subj_file){
  readData <- read.csv(file)
  Rawdata <- rbind(Rawdata, readData)
}
rm(readData)
Rawdata <- Rawdata %>% filter(RT > 0.5)
Rawdata <- Rawdata %>% filter(ID != 1 & ID != 3 & ID != 5 & ID != 6)

yjw2_test_raw <- Rawdata %>% select(ID, cond, a1, a2, a3, a4, response_key, ox, RT)
yjw2_test_raw_filtered <- yjw2_test_images %>% inner_join(yjw2_test_raw, by ="ID") %>%
  filter(a1 == image | a2 == image | a3 == image | a4 == image)

yjw2_test_miss <- yjw2_ex_miss  %>% inner_join(yjw2_test_raw, by ="ID") %>%
  filter(a1 == image | a2 == image | a3 == image | a4 == image)

yjw2_test_fa <- yjw2_ex_fa  %>% inner_join(yjw2_test_raw, by ="ID") %>%
  filter(a1 == image | a2 == image | a3 == image | a4 == image)
yjw2_test_raw$Response = factor(yjw2_test_raw$response_key, levels = c("d","f","j","k"),
                                labels = c("a1","a2",
                                           "a3","a4"))
yjw2_test <- yjw2_test_raw %>% group_by(ID,cond) %>% summarise(Corr = mean(ox), Rt = mean(RT)) %>% ungroup()
yjw2_test$Condition = factor(yjw2_test$cond, levels = c(0,1,2,3,4,5),
                             labels = c("Target","Match", "Mismatch","Distractor1",
                                        "Distractor2","Baseline"))
yjw2_test_miss <- yjw2_test_miss %>% group_by(ID, Condition) %>%
  summarise(Corr = mean(ox), Rt = mean(RT)) %>% ungroup()

yjw2_test_fa <- yjw2_test_fa %>% group_by(ID, Condition) %>%
  summarise(Corr = mean(ox), Rt = mean(RT)) %>% ungroup()

yjw2_test$Case = factor(yjw2_test$cond, levels = c(0,1,2,3,4),
                        labels = c("Target","ColorM", "ShapeM",
                                   "Neither","Baseline"))
yjw2_test$Case = factor(yjw2_test$cond, levels = c(0,1,2,3,4,5),
                             labels = c("Target","Match", "Mismatch","Distractor1",
                                        "Distractor2","Baseline"))
yjw2_test[,4] <- yjw2_test[,4]*1000
mean(yjw2_test$Corr) #overall accuracy
print(yjw2_test %>% group_by(ID, Condition) %>% summarise(Corr = mean(Corr)), n = 100 )

#Visualization
#memory accuracy per condition
ggbarplot(yjw2_test, x = "Condition", y = "Corr", fill = "Condition", color = "black",
          order = c("Target","Match", "Mismatch","Distractor1","Distractor2","Baseline"), 
          size = 0.5,position = position_dodge(0.8), ylim = c(0.3,0.8),
          bar.width = 0.8, add = "mean_ci") + xlab('Condition') + ylab('Proportion Correct')+
  scale_fill_manual(breaks = c("Target","Match", "Mismatch","Distractor1","Distractor2","Baseline"), 
                    values = c("red","orange","skyblue","green","grey","black")) +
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


#memory accuracy per order
yjw2_test$Order <- as.factor(yjw2_test$Order)
ggbarplot(yjw2_test, x = "Order", y = "Corr", fill = "Order", color = "black", 
          size = 0.5,position = position_dodge(0.8),
          bar.width = 0.8, add = "mean_ci") + xlab('Counterbalance') + ylab('Proportion Correct')+
  scale_fill_manual(breaks = c("0","1"), 
                    values = c("red","orange")) +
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
#memory accuracy per condition x order
ggbarplot(yjw2_test, x = "Condition", y = "Corr", fill = "Order",
          order = c('Target','TSD', 'Distractor','Baseline'), position = position_dodge(0.8),
          size = 0.5,add = "mean_ci") + xlab('Condition') + ylab('Proportion Correct')+
  scale_fill_manual(breaks = c("0","1"), 
                    values = c("red","orange")) +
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
    axis.ticks.x = element_blank()) +labs(fill = NULL)
#rt
ggbarplot(yjw2_test, x = "Condition", y = "Rt", fill = "Condition", color = "black",
          order = c('Target','Match', 'Mismatch','Distractor1','Distractor2', 'Baseline'), 
          size = 0.5, position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Condition') + ylab('Reaction time (ms)')+
  scale_fill_manual(breaks = c("Target","TSD", "Distractor","Baseline"), 
                    values = c("red","orange","skyblue","green", "grey","black")) +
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

#data for Jasp
yjw2_test_jasp <- yjw2_test %>% select(ID, Corr, Condition)
yjw2_test_jasp <- yjw2_test_jasp %>% group_by(ID, Condition) %>%
  summarise(Corr = mean(Corr)) %>% ungroup
yjw2_test_jasp <- yjw2_test_jasp %>%  
  spread(key = Condition, value = Corr)
write.csv(yjw2_test_jasp, "exp4_test.csv")

#One-way rm ANOVA
yjw2_test_aov <- aov(Corr ~ Condition + Error(ID, Condition), yjw2_test)
summary(yjw2_test_aov) #plus p-value
yjw2_test %>% pairwise_t_test(
  Corr~Condition, paired = TRUE,
  p.adjust.method = "bonferroni"
)

#Correlation========
#Target enhancement & Suppression
exp4_test_corr_teds <- exp4_test
exp4_test_corr_teds$Effect = factor(exp4_test_corr_teds$cond, levels = c(0,1,2,3),
                             labels = c("Target","Distractor",
                                        "Distractor","Baseline"))
exp4_test_corr_teds <- exp4_test_corr_teds %>% group_by(ID, Effect) %>% summarise(Corr = mean(Corr)) %>% 
  ungroup()
exp4_test_corr_teds <- exp4_test_corr_teds %>% spread(key = Effect, value = Corr)
exp4_test_corr_teds$Enhancement = exp4_test_corr_teds$Target - exp4_test_corr_teds$Baseline
exp4_test_corr_teds$Suppression = exp4_test_corr_teds$Baseline - exp4_test_corr_teds$Distractor

cor.test(exp4_test_corr_teds$Enhancement, exp4_test_corr_teds$Suppression)
plot(exp4_test_corr_teds$Suppression~exp4_test_corr_teds$Enhancement)

#Target enhancement & TSD
exp4_test_corr_tsd <-exp4_test %>% filter(Condition != "Distractor") %>% select(ID, Condition, Corr) 
exp4_test_corr_tsd <- exp4_test_corr_tsd  %>% spread(key = Condition, value = Corr)
exp4_test_corr_tsd$Enhancement = exp4_test_corr_tsd$Target - exp4_test_corr_tsd$Baseline
exp4_test_corr_tsd$Suppression = exp4_test_corr_tsd$Baseline - exp4_test_corr_tsd$TSD

cor.test(exp4_test_corr_tsd$Enhancement, exp4_test_corr_tsd$Suppression)
plot(exp4_test_corr_tsd$Suppression~exp4_test_corr_tsd$Enhancement)

#Target enhancement & Distractor
exp4_test_corr_dist <-exp4_test %>% filter(Condition != "TSD") %>% select(ID, Condition, Corr) 
exp4_test_corr_dist <- exp4_test_corr_dist  %>% spread(key = Condition, value = Corr)
exp4_test_corr_dist$Enhancement = exp4_test_corr_dist$Target - exp4_test_corr_dist$Baseline
exp4_test_corr_dist$Suppression = exp4_test_corr_dist$Baseline - exp4_test_corr_dist$Distractor

cor.test(exp4_test_corr_dist$Enhancement, exp4_test_corr_dist$Suppression)
plot(exp4_test_corr_dist$Suppression~exp4_test_corr_dist$Enhancement)


# miss (error 1/25: by ID 34)
exp4_test_miss <- exp4_test_raw %>% filter(ID == 3 | ID == 6 | ID == 10 | ID == 13 | ID == 14 | ID == 16 | ID == 19 |
                                             ID == 27 | ID == 28 | ID == 29 | ID == 30 | ID == 32)
exp4_test_miss <- exp4_test_miss %>% filter(cond == 0 & ox == 0) %>% select(ID, a1, a2, a3, a4, ox, RT, Response)

#false alarm (error 5/23: by ID 34)
exp4_test_fa <- exp4_test_raw %>% filter(ID == 1 | ID == 2 | ID == 3 | ID == 5 | ID == 7 | ID == 12| ID == 13 |
                                             ID == 16 | ID == 17 | ID == 18 | ID == 24 | ID == 27 | ID == 29 | ID == 30 |
                                           ID == 32)
exp4_test_fa <- exp4_test_fa %>% filter(cond != 0 & ox == 0) %>% select(ID, a1, a2, a3, a4, ox, RT, Response)
