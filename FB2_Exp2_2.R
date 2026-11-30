# FB2_20231122
# Ready!
# get ready
rm(list=ls())
set.seed(4228) # for replication

# load packages 
pacman::p_load(tidyverse, emmeans, knitr, papaja, psych, dplyr, afex, readr, ggpubr, rstatix, ggsci, psycho,
               rstanarm, bayestestR, brms, glmm, trimr, sysfonts, showtext)
options(knitr.kable.NA = '') # hide NA with knitr function

#load filelist
basedir <- "/Users/juyeonjoe/Desktop/exp2"
setwd(basedir)
subj_file <- list.files(basedir)

#combine files 
Rawdata <- data.frame()
for (file in subj_file){
  readData <- read.csv(file) %>% select(c("participant","Block_Location","Ans","RC", "Type","main_test_key.corr","main_test_key.rt",
                                          "Blocks.thisN","main_test_key.keys"))
  Rawdata <- rbind(Rawdata, readData)
}
rm(readData)

Rawdata <- Rawdata %>% rename("Array" = Type)

Rawdata <- Rawdata %>% filter(Ans == 1 | Ans == 2) %>% rename("ID" = participant, "Corr" = main_test_key.corr, 
                                                              "RT" = main_test_key.rt, "Blocks" = Blocks.thisN)
Rawdata$BlckCond = factor(Rawdata$Block_Location, levels=c(1,2,3,4), labels=c("Unilateral","Unilateral",
                                                                              "Bilateral","Bilateral"))

Rawdata[,7] <- Rawdata[,7]*1000

print(Rawdata %>% group_by(ID) %>% summarise(mean(Corr)), n =100)
mean(Rawdata$Corr)

Rawdata <- Rawdata %>% mutate(Key = ifelse(main_test_key.keys == "s", "1",
                                           ifelse(main_test_key.keys == "k", "0", "what")))

Rawdata <- Rawdata %>% mutate(TestProbe = ifelse(Ans == 1, "Match",
                                                 ifelse(Ans == 2 & RC == 1, "ST+DL",
                                                        ifelse(Ans ==2 & RC == 2, "DT+SL",
                                                               ifelse(Ans == 2 & RC == 3, "DT+DL", "what")))))


Rawdata$Arrayorder = factor(Rawdata$Array, levels=c(1,2,3,4,5,6,7,8), 
                            labels=c( "first","first","second","second",
                                      "first","first","second","second"))

Rawdata <- Rawdata %>% mutate(Type = ifelse(Ans == 1, "Same",
                                             ifelse(Ans == 2 & RC == 1, "ST+DL",
                                                    ifelse(Ans ==2 & RC == 2, "DT+SL",
                                                           ifelse(Ans == 2 & RC == 3, "DT+DL", "what")))))

#STR
CountGraph <- Rawdata
CountGraph <- CountGraph %>% mutate(Temporal = ifelse(Ans == 2 & RC == 1, "0",
                                                      ifelse(Ans == 2 & RC == 2, "±1",
                                                             ifelse(Ans == 2 & RC == 3, "±1",
                                                                    ifelse(Ans == 1, "0", "what")))))

CountGraph <- CountGraph %>% mutate(Spatial = ifelse(Ans == 2 & RC == 1, "±1",
                                                     ifelse(Ans == 2 & RC == 2, "0",
                                                            ifelse(Ans == 2 & RC == 3, "±1",
                                                                   ifelse(Ans == 1, "0", "what")))))



CountGraph <- CountGraph %>% filter(Key == "1")
a <- CountGraph %>% filter(BlckCond == "Bilateral")
CrossTable(a$Spatial, a$Temporal)



CountGraph <- CountGraph %>% mutate(ReportCond = ifelse(Ans == 1, "Same",
                                                        ifelse(Ans == 2 & Temporal == "0" & Spatial != "0", "STDL",
                                                               ifelse(Ans == 2 & Temporal != "0" & Spatial == "0", "DTSL",
                                                                      ifelse(Ans == 2 & Temporal != "0" & Spatial != "0","DTDL", "what")))))
CountGraph <- CountGraph %>% select(ID, BlckCond, ReportCond, Key)
CountGraph$Key <- as.numeric(CountGraph$Key)
CountGraph <- CountGraph %>% group_by(ID, BlckCond, ReportCond) %>% summarise(Key = mean(Key)) %>% ungroup()
write.csv(CountGraph, "CountGraph.csv")
#BlckCond
acc_raw_BC <- Rawdata %>% group_by(ID, BlckCond) %>% summarise(Corr = mean(Corr)) %>% ungroup()

ggbarplot(acc_raw_BC, x = "BlckCond", y = "Corr", fill = "BlckCond", color = "black", size= 0.5, ylim = c(0.4, 0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, add = "mean_ci") + border(color = "black", size = 0.8) +
  scale_fill_cosmic(palette = "hallmarks_light", alpha = 0.5)

aov_BC <- anova_test(data = acc_raw_BC, dv = Corr, wid = ID, within = BlckCond)
get_anova_table(aov_BC)

jasp_BC <- data.frame()
jasp_BC <- acc_raw_BC %>% spread(key = BlckCond, value = Corr)
write.csv(jasp_BC, "jasp_BC.csv")

#ST_signal
sig_raw_BC <- Rawdata %>% group_by(ID, BlckCond) %>% select("ID","BlckCond", "Ans", "Corr") %>% ungroup()
sig_raw_BC <- sig_raw_BC %>% mutate(dprime = ifelse(Ans == 2 & Corr == 1, 'CR',
                                                            ifelse(Ans == 2 & Corr == 0, 'FA',
                                                                   ifelse(Ans == 1 & Corr == 1, 'HIT',
                                                                          ifelse(Ans == 1 & Corr == 0, 'MISS','what')))))
sig_BC <- sig_raw_BC %>% group_by(ID, BlckCond) %>% count(dprime)
sig_BC <- sig_BC %>% spread(key = dprime, value = n)
sig_BC[is.na(sig_BC)] = 0
BC_signal <- psycho::dprime(n_hit = sig_BC$HIT, n_fa = sig_BC$FA, n_miss = sig_BC$MISS, 
                              n_cr = sig_BC$CR, n_targets = sig_BC$HIT+sig_BC$MISS, 
                              n_distractors = sig_BC$FA + sig_BC$CR, adjusted = TRUE)
SIG_BC <- data.frame()
SIG_BC <- cbind(sig_BC, BC_signal)

ggbarplot(SIG_BC, x = "BlckCond", y = "dprime", fill = "BlckCond", color = "black", size= 0.5, 
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, add = "mean_ci") + 
  border(color = "black", size = 0.8) +
  scale_fill_aaas()

#STR_signal
sig_raw_BCR <- Rawdata %>% group_by(ID, BlckCond, RC) %>% select("ID","BlckCond", "Ans", "Corr", "RC") %>% ungroup()
sig_raw_BCR <- sig_raw_BCR %>% mutate(dprime = ifelse(Ans == 2 & Corr == 1, 'CR',
                                                    ifelse(Ans == 2 & Corr == 0, 'FA',
                                                           ifelse(Ans == 1 & Corr == 1, 'HIT',
                                                                  ifelse(Ans == 1 & Corr == 0, 'MISS','what')))))
sig_raw_BCR$Type = factor(sig_raw_BCR$RC, levels=c(1,2,3), labels=c("ST+DL","DT+SL","DT+DL"))
sig_BCR<- sig_raw_BCR %>% group_by(ID, BlckCond,Type) %>% count(dprime)
sig_BCR <- sig_BCR %>% spread(key = dprime, value = n)
sig_BCR[is.na(sig_BCR)] = 0
BCR_signal <- psycho::dprime(n_hit = sig_BCR$HIT, n_fa = sig_BCR$FA, n_miss = sig_BCR$MISS, 
                            n_cr = sig_BCR$CR, n_targets = sig_BCR$HIT+sig_BCR$MISS, 
                            n_distractors = sig_BCR$FA + sig_BCR$CR, adjusted = TRUE)
SIG_BCR <- data.frame()
SIG_BCR <- cbind(sig_BCR, BCR_signal)

ggbarplot(SIG_BCR, x = "Type", y = "dprime", fill = "Type", color = "black", size= 0.5, add = "mean_ci",
          facet.by = "BlckCond", position = position_dodge(0.8), bar.width = 0.8, 
          order = c("ST+DL","DT+SL","DT+DL")) + border(color = "black", size = 0.8) +
  scale_fill_cosmic(palette = "hallmarks_light", alpha = 0.3)

jasp_sig_BCR_uni <- SIG_BCR %>% filter(BlckCond == "Unilateral") %>% select(ID, Type, dprime)
jasp_sig_BCR_uni <- jasp_sig_BCR_uni %>% spread(key = Type, value = dprime)
jasp_sig_BCR_bi <- SIG_BCR %>% filter(BlckCond == "Bilateral") %>% select(ID, Type, dprime)
jasp_sig_BCR_bi <- jasp_sig_BCR_bi %>% spread(key = Type, value = dprime)
jasp_sig_BCR <- merge(jasp_sig_BCR_uni,jasp_sig_BCR_bi, by = "ID")
write.csv(jasp_sig_BCR, "BCR.csv")

#=== R
acc_raw_R <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, RC) %>% summarise(Corr = mean(Corr)) %>% 
  convert_as_factor(RC) %>% ungroup()
acc_raw_R$Type = factor(acc_raw_R$RC, levels=c(1,2,3), labels=c("ST+DL","DT+SL","DT+DL"))

ggbarplot(acc_raw_R, x = "Type", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", 
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 

#anova
aov_R <- anova_test(data = acc_raw_R, dv = Corr, wid = ID, within = Type)
get_anova_table(aov_R)

acc_raw_R <- acc_raw_R %>% select("ID","Type","Corr")
jasp_R <- acc_raw_R %>% spread(key = Type, value = Corr)
write.csv(jasp_R,"jasp_R.csv")


#==R sensitivity
#STDS
sig_raw_R_stds <- Rawdata %>% filter(Ans == 1 | RC == 1)
sig_raw_R_stds <- sig_raw_R_stds %>% select("ID", "Ans", "Corr")
sig_raw_R_stds <- sig_raw_R_stds %>% mutate(dprime = ifelse(Ans == 2 & Corr == 1, 'CR',
                                              ifelse(Ans == 2 & Corr == 0, 'FA',
                                                     ifelse(Ans == 1 & Corr == 1, 'HIT',
                                                            ifelse(Ans == 1 & Corr == 0, 'MISS','what')))))
sig_R_stds <- sig_raw_R_stds %>% group_by(ID) %>% count(dprime)
sig_R_stds <- sig_R_stds %>% spread(key = dprime, value = n)
sig_R_stds[is.na(sig_R_stds)] = 0
STDS_signal <- psycho::dprime(n_hit = sig_R_stds$HIT, n_fa = sig_R_stds$FA, n_miss = sig_R_stds$MISS, 
                              n_cr = sig_R_stds$CR, n_targets = sig_R_stds$HIT+sig_R_stds$MISS, 
                              n_distractors = sig_R_stds$FA + sig_R_stds$CR, adjusted = TRUE)
sig_STDS <- data.frame()
sig_STDS <- cbind(sig_R_stds, STDS_signal) %>% select("ID","dprime") %>% rename("ST+DL" = dprime)
rm(sig_raw_R_stds)

#anova
aov_sig_R <- anova_test(data = sig_r, dv = dprime, wid = ID, within = Type)
get_anova_table(aov_sig_R)

sig_r_jasp <- sig_r %>% select("ID","Type","dprime")
sig_r_jasp <- sig_r_jasp %>% spread(key = Type, value = dprime)
write.csv(sig_r_jasp,"sig_r_jasp.csv")

# BlckCond + R
acc_raw_BCR <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, BlckCond, RC) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_BCR$Type = factor(acc_raw_BCR$RC, levels=c(1,2,3), labels=c("ST+DL","DT+SL","DT+DL"))
acc_raw_BCR <- acc_raw_BCR %>% convert_as_factor(Type, BlckCond)
ggbarplot(acc_raw_BCR, x = "Type", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
        facet.by = "BlckCond", position = position_dodge(0.8), bar.width = 0.8, 
        order = c("ST+DL","DT+SL","DT+DL")) + border(color = "black", size = 0.8) +
  scale_fill_cosmic(palette = "hallmarks_light", alpha = 0.3)


# Unilateral 
acc_raw_uni_updown <- Rawdata %>% filter(BlckCond == "Unilateral") %>% group_by(ID, Block_Location) %>% 
  summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_uni_updown, x = "Block_Location", y = "Corr", color = "black", 
          fill = "Block_Location", size= 0.5, add = "mean_ci", 
          position = position_dodge(0.8), bar.width = 0.8) 

acc_raw_uni_updown <- Rawdata %>% filter(BlckCond == "Bilateral") %>% group_by(ID, Block_Location) %>% 
  summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_uni_updown, x = "Block_Location", y = "Corr", color = "black", 
          fill = "Block_Location", size= 0.5, add = "mean_ci", 
          position = position_dodge(0.8), bar.width = 0.8) 


#Order
acc_raw_order <- Rawdata %>% filter(Type == "ST+DL")
acc_raw_order <- acc_raw_order %>% group_by(ID, Order,BlckCond) %>% summarise(Corr = mean(Corr)) %>% ungroup()
ggbarplot(acc_raw_order, x = "Order", y = "Corr", add = "mean_ci", fill = "Order", ylim = c(0.3,0.9),
          facet.by = "BlckCond")
acc_raw_order <- acc_raw_order %>% unite(OrderCond, BlckCond, Order)
jasp_order <- acc_raw_order %>% spread(key = OrderCond, value = Corr)
write.csv(jasp_order, "jasp_order.csv")

#jasp
jasp_BCR_uni <- acc_raw_BCR %>% filter(BlckCond == "Unilateral") %>% group_by(ID, Type) %>% 
  summarise(Corr = mean(Corr)) %>% ungroup()
jasp_BCR_uni <- jasp_BCR_uni %>% spread(key = Type, value = Corr) %>% rename("uni_STDS" = 'ST+DL', 
                                                                             "uni_DTSS" = 'DT+SL',
                                                                             "uni_DTDS" = 'DT+DL')
jasp_BCR_bi <- acc_raw_BCR %>% filter(BlckCond == "Bilateral") %>% group_by(ID, Type) %>% 
  summarise(Corr = mean(Corr)) %>% ungroup()
jasp_BCR_bi <- jasp_BCR_bi %>% spread(key = Type, value = Corr) %>% rename("bi_STDS" = 'ST+DL', 
                                                                             "bi_DTSS" = 'DT+SL',
                                                                             "bi_DTDS" = 'DT+DL')
jasp_BCR <- merge(jasp_BCR_uni,jasp_BCR_bi, by = 'ID')
write.csv(jasp_BCR,"BCR.csv")

#anova
aov_raw_STR <- acc_raw_STR %>% select(ID, STC, Type, Corr)
aov_STR <- aov(Corr ~ Type*STC, data = aov_raw_STR)
summary(aov_STR)

jasp_STR <- aov_raw_STR %>% spread(key = Type, value = Corr)
write.csv(jasp_R,"jasp_R.csv")

# ======RT=======
rawRT <- Rawdata %>% filter(RT > 200)


# R
rt_raw_R <- rawRT %>% filter(Ans == 2) %>% group_by(ID, RC) %>% summarise(RT = mean(RT)) %>% 
  convert_as_factor(RC) %>% ungroup()
rt_raw_R$Type = factor(rt_raw_R$RC, levels=c(1,2,3), labels=c('ST+DL','DT+SL','DT+DL'))

ggbarplot(rt_raw_R, x = "Type", y = "RT", fill = "Type", color = "black", size= 0.5, add = "mean_ci", 
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 

aov_rt_R <- anova_test(data = rt_raw_R, dv = RT, wid = ID, within = Type)
get_anova_table(aov_rt_R)

jasp_rt_r <- rt_raw_R %>% select(ID, Type, RT) %>% spread(key = Type, value = RT)
write.csv(jasp_rt_r, "RT_r.csv")

rt_stat.test <- rt_raw_R %>% pairwise_t_test(RT ~ Type, paired = TRUE, p.adjust.method = 
                                             "bonferroni")

# BlockCond + R
rt_raw_BCR <- rawRT %>% filter(Ans == 2) %>% group_by(ID,BlckCond, RC) %>% summarise(RT = mean(RT)) %>% ungroup()
rt_raw_BCR$Type = factor(rt_raw_BCR$RC, levels=c(1,2,3), labels=c('ST+DL','DT+SL','DT+DL'))
ggbarplot(rt_raw_BCR, x = "Type", y = "RT", fill = "Type", color = "black", size= 0.5, add = "mean_ci",
          facet.by = "BlckCond", position = position_dodge(0.8), bar.width = 0.8, 
          order = c("ST+DL","DT+SL","DT+DL")) + border(color = "black", size = 0.8) +
  scale_fill_cosmic(palette = "hallmarks_light", alpha = 0.3)
#same different response
rt_raw_resp <- rawRT %>% group_by(ID, Ans) %>% summarise(RT = mean(RT)) %>% ungroup()
rt_raw_resp$Resp = factor(rt_raw_resp$Ans, levels=c(1,2), labels=c("same","different"))
rt_raw_resp <- rt_raw_resp %>% convert_as_factor(Resp)
ggbarplot(rt_raw_resp, x = "Resp", y = "RT", fill = "Resp", color = "black", size= 0.5, add = "mean_ci",
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 


#==signal detection=====
sgn_raw <- Rawdata %>% select(ID,BlckCond, Ans,Corr)
sgn_raw <- sgn_raw %>% mutate(detect = ifelse(Ans == 1 & Corr ==1, 'hit',
                                             ifelse(Ans == 1 & Corr == 0, 'miss',
                                                    ifelse(Ans == 2 & Corr == 1, 'cr',
                                                           ifelse(Ans ==2 & Corr == 0, 'fa', 'what')))))
sgn_raw <- sgn_raw %>% group_by(ID, BlckCond, detect) %>% count(detect) %>% ungroup()
sgn_raw <- sgn_raw %>% spread(key = detect, value = n)
sgn_indices <- psycho::dprime(sgn_raw$hit, sgn_raw$fa, sgn_raw$miss, sgn_raw$cr)
sgn_raw <- cbind(sgn_raw, sgn_indices)
rm(sgn_indices)
sgn_raw$Hitrate <- sgn_raw$hit/(sgn_raw$hit+sgn_raw$miss)
sgn_raw$Farate <- sgn_raw$fa/(sgn_raw$fa+sgn_raw$cr)

jasp_sgn <- sgn_raw %>% select(ID, BlckCond, dprime)
jasp_sgn <- jasp_sgn %>% spread(key = BlckCond, value = dprime)
write.csv(jasp_sgn, "jasp_sgn.csv")

F2a <- ggbarplot(sgn_raw, x = "BlckCond", y = "dprime", fill = "BlckCond", color = "black",
                 order = c("Unilateral","Bilateral"), size = 0.5, position = position_dodge(0.8), 
                 bar.width = 0.8, add = "mean_ci", ylim = c(0.6, 1.2), ylab = "Sensitivity", xlab = "Hemifield Condition") +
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
F2a

F2b_data <- Rawdata %>% filter(Ans == 2)
F2b_data <- F2b_data %>% group_by(ID, BlckCond, Type) %>% summarise(Corr = mean(Corr)) %>% ungroup()


F2b <- ggbarplot(F2b_data, x = "Type", y = "Corr", fill = "Type", color = "black", facet.by = "BlckCond",
                    order = c('ST+DL','DT+SL','DT+DL'), size = 0.5, ylim = c(0.6,0.9), position = position_dodge(0.8), 
                    bar.width = 0.8, add = "mean_ci") + xlab('Reference frame Condition') + ylab('Proportion Correct')+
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
  )
F2b 

F2 <- ggarrange(F2a, F2b, labels = c("A","B"))
F2
ggsave("F2.png", width = 12, height = 5, dpi = 300)
## Figure
fg_st2 <- ggbarplot(acc_raw_BC, x = "BlckCond", y = "Corr", fill = "BlckCond", color = "black",
                   order = c('Unilateral','Bilateral'), size = 0.5, ylim = c(0.5,0.9), position = position_dodge(0.8), 
                   bar.width = 0.8, add = "mean_ci", legend.title = "ISI",
                   palette = c("#F39B7FB2", "#8491B4B2"),) + xlab('Hemifield Condition') + ylab('Proportion Correct')+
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
fg_st2


stat.test <- acc_raw_R %>% pairwise_t_test(Corr ~ Type, paired = TRUE, p.adjust.method = 
                                             "bonferroni")

stat.test <- tibble::tribble(
  ~group1, ~group2, ~p.adj, ~p.signif,
  "ST+DL", "DT+SL", 1.000, "ns",
  "DT+SL", "DT+DL", 0.006, "**",
  "ST+DL", "DT+DL", 0.007, "**" )

stat.test <- stat.test %>%
  mutate(y.position = c(0.84,0.86,0.88))

ggbarplot(acc_raw_BCR, x = "Type", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          facet.by = "BlckCond", position = position_dodge(0.8), bar.width = 0.8, 
          order = c("ST+DL","DT+SL","DT+DL")) + border(color = "black", size = 0.8) +
  scale_fill_cosmic(palette = "hallmarks_light", alpha = 0.3)

fg_bcr <- ggbarplot(acc_raw_BCR, x = "Type", y = "Corr", fill = "#4DBBD5B2", color = "black", facet.by = "BlckCond",
                  order = c('ST+DL','DT+SL','DT+DL'), size = 0.5, ylim = c(0.5,0.9), position = position_dodge(0.8), 
                  bar.width = 0.8, add = "mean_ci") + xlab('Reference frame Condition') + ylab('Proportion Correct')+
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
   )
fg_bcr 


stat.test2 <- sig_r %>% pairwise_t_test(dprime ~ Type, paired = TRUE, p.adjust.method = 
                                             "bonferroni")

stat.test2 <- tibble::tribble(
  ~group1, ~group2, ~p.adj, ~p.signif,
  "ST+DL", "DT+SL", 1, "ns",
  "DT+SL", "DT+DL", 0.004, "**",
  "ST+DL", "DT+DL", 0.010, "*" )

stat.test2 <- stat.test2 %>%
  mutate(y.position = c(1.17,1.27,1.35))

fg_sig <- ggbarplot(sig_r, x = "Type", y = "dprime", fill = "#4DBBD5B2", color = "black",
                  order = c('ST+DL','DT+SL','DT+DL'), size = 0.5, ylim = c(0.3,1.45) ,position = position_dodge(0.8), 
                  bar.width = 0.8, add = "mean_ci") + xlab('Reference frame Condition') + ylab("Sensitivity ('d')")+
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
  ) +  stat_pvalue_manual(stat.test2 , label = "p.signif" ,
                          bracket.size = 0.5, bracket.nudge.y = 0, tip.length = 0.01)

fg_sig


fg_exp2 <- ggarrange(fg_st2, fg_bcr, labels = c("A","B"),ncol = 2, nrow = 1)
fg_exp2
ggsave("fg_exp2.png", width = 12, height = 5, dpi = 300)

fg_exp2a <- ggbarplot(acc_raw_BCR, x = "Type", y = "Corr", fill = "Type", color = "black",
                     order = c('ST+DL','DT+SL','DT+DL'), size = 0.5, 
                     ylim = c(0.5,0.9) ,position = position_dodge(0.8), facet.by = "BlckCond",
                     bar.width = 0.8, add = "mean_ci") + xlab('Reference frame') + ylab("Proportion correct") +
  theme(plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
        panel.background = element_blank(),
        axis.line = element_line(color = "black"),
        axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
        axis.text = element_text(size = 9, color = "black", family = "sans"),
        axis.text.x = element_text(size = 12),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.ticks.x = element_blank(),
        strip.background = element_rect(fill = "white", color = "white"),
        strip.text = element_text(size = 12, face = "bold"),
        legend.position = "False"
  )
ggsave("fg_exp2a.png", width = 7, height = 5, dpi = 300)


fg_exp2_0819_same <- Rawdata %>% filter(Ans == 1)
fg_exp2_0819_same <- fg_exp2_0819_same %>% group_by(ID, BlckCond, Type) %>% summarise(Corr = mean(Corr)) 

fg_exp2_0819_d <- Rawdata %>% filter(Ans == 2)
fg_exp2_0819_d <- fg_exp2_0819_d %>% group_by(ID, BlckCond, Type) %>%  summarise(Corr = mean(Corr)) 

fg_exp2_0819 <- rbind(fg_exp2_0819_same,fg_exp2_0819_d)

fg_exp2_0819$Type <- factor(fg_exp2_0819$Type, levels = c("Same", "ST+DL","DT+SL","DT+DL"))
fg_ex2d <- ggbarplot(fg_exp2_0819, x = "Type", y = "Corr", fill = "Type", color = "black",
                      size = 0.5, facet.by = "BlckCond",
                     ylim = c(0.2,0.9) ,position = position_dodge(0.8), 
                     bar.width = 1.5, add = "mean_ci") + xlab('Spatial distance') + ylab("Proportion correct") +
  theme(plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
        panel.background = element_blank(),
        axis.line = element_line(color = "black"),
        axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
        axis.text = element_text(size = 9, color = "black", family = "sans"),
        axis.text.x = element_text(size = 12),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(margin = margin(r = 10)),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.ticks.x = element_blank(),
        strip.background = element_rect(fill = "white", color = "white"),
        strip.text = element_text(size = 12, face = "bold")
  ) + scale_fill_discrete(limits = c("Same", "ST+DL", "DT+SL","DT+DL")) 
fg_ex2d

ggsave("fg_exp2d.png", width = 7, height = 5, dpi = 300)
