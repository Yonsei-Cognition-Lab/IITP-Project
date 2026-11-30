# FB2_20230817
# Ready!
# get ready
rm(list=ls())
set.seed(4228) # for replication

# load packages 
pacman::p_load(tidyverse, emmeans, knitr, papaja, psych, dplyr, afex, readr, ggpubr, rstatix, ggsci, psycho,
               rstanarm, bayestestR, brms, glmm, trimr, sysfonts, showtext, gmodels)
options(knitr.kable.NA = '') # hide NA with knitr function

#load filelist
basedir <- "/Users/juyeonjoe/Desktop/rdata"
setwd(basedir)
subj_file <- list.files(basedir)

#combine files 
Rawdata <- data.frame()
for (file in subj_file){
  readData <- read.csv(file) %>% select(c("participant","SC","TC","Ans","RC", "Type","main_test_key.corr","main_test_key.rt",
                                          "Blocks.thisN","main_test_key.keys"))
  Rawdata <- rbind(Rawdata, readData)
}
rm(readData)

Rawdata <- Rawdata %>% filter(Ans == 1 | Ans == 2) %>% rename("ID" = participant, "Corr" = main_test_key.corr, 
                                                              "RT" = main_test_key.rt, "Blocks" = Blocks.thisN)

Rawdata <- Rawdata %>% rename("Array" = Type)

Rawdata$Space = factor(Rawdata$SC, levels=c(1,2), labels=c("Near","Far"))
Rawdata$ISI = factor(Rawdata$TC, levels=c(1,2), labels=c("Short","Long"))
Rawdata$Type = factor(Rawdata$RC, levels=c(1,2,3), labels=c("ST+DL","DT+SL","DT+DL"))

Rawdata <- Rawdata %>% mutate(TestProbe = ifelse(Ans == 1, "Match",
                                              ifelse(Ans == 2 & RC == 1, "ST+DL",
                                                     ifelse(Ans ==2 & RC == 2, "DT+SL",
                                                            ifelse(Ans == 2 & RC == 3, "DT+DL", "what")))))

Rawdata <- Rawdata %>% mutate(Key = ifelse(main_test_key.keys == "s", "1",
                                           ifelse(main_test_key.keys == "k", "0", "what")))



Rawdata$Arrayorder = factor(Rawdata$Array, levels=c(1,2,3,4,5,6,7,8), 
                            labels=c( "first","first","second","second",
                                     "first","first","second","second"))


print(Rawdata %>% group_by(ID) %>% summarise(mean(Corr)), n =100)

meanCorr <- Rawdata %>% group_by(ID) %>% summarise(mean(RT)) %>% ungroup()
mean(meanCorr$`mean(RT)`)
sd(meanCorr$`mean(RT)`)

# Nonmatch vs. Match ========

























#STR
CountGraph <- Rawdata %>% select(ID, SC, TC, Ans, RC, Key)
CountGraph <- CountGraph %>% mutate(Temporal = ifelse(Ans == 2 & RC == 1, "0",
                                                      ifelse(Ans == 2 & RC == 2, "±1",
                                                             ifelse(Ans == 2 & RC == 3, "±1",
                                                                    ifelse(Ans == 1, "0", "what")))))

CountGraph <- CountGraph %>% mutate(Spatial = ifelse(Ans == 2 & RC == 1, "±1",
                                                      ifelse(Ans == 2 & RC == 2, "0",
                                                             ifelse(Ans == 2 & RC == 3, "±1",
                                                                    ifelse(Ans == 1, "0", "what")))))

CountGraph <- CountGraph %>% filter(Key == "1")
CountGraph %>% filter(SC == 1 & TC == 1) %>% group_by(Temporal, Spatial) %>% count(Key)

a <- CountGraph %>% filter(SC == 2 & TC == 2)
table(a$Temporal,a$Key)
CrossTable(a$Spatial, a$Temporal)

#ST
acc_raw_ST <- Rawdata %>% filter(Ans == 1) %>% group_by(ID, Space, ISI) %>% summarise(Corr = mean(Corr)) %>% 
  convert_as_factor(Space, ISI) %>% ungroup()

ggline(acc_raw_ST, x = "Space", y = "Corr", palette = "npg", 
       add = "mean_ci")
ggbarplot(acc_raw_ST, x = "Space", y = "Corr", facet.by= "ISI", fill = "Space",
          color = "black", size= 0.5, ylim = c(0.4, 0.7), 
          position = position_dodge(0.8), bar.width = 0.8, 
          add = "mean_ci") + border(color = "black", size = 0.8) +
  scale_fill_grey(start = 0.7, end = 0.5)

aov_ST <- anova_test(data = acc_raw_ST, dv = Corr, wid = ID, within = c(Space, ISI))
get_anova_table(aov_ST)

jasp_ST <- data.frame()
jasp_ST_C <- acc_raw_ST %>% spread(key = ISI, value = Corr)
jasp_ST_N <- jasp_ST_C %>% filter(Space == "Near") 
jasp_ST_F <- jasp_ST_C %>% filter(Space == "Far") 
jasp_ST <- cbind(jasp_ST_N,jasp_ST_F)
rm(jasp_ST_F,jasp_ST_N, jasp_ST_C)
write.csv(jasp_ST, "jasp_ST.csv")

#ST_signal
sig_raw_st <- Rawdata %>% group_by(ID, Space, ISI) %>% select("ID","Space","ISI", "Ans", "Corr")
sig_raw_st <- sig_raw_st %>% mutate(dprime = ifelse(Ans == 2 & Corr == 1, 'CR',
                                                            ifelse(Ans == 2 & Corr == 0, 'FA',
                                                                   ifelse(Ans == 1 & Corr == 1, 'HIT',
                                                                          ifelse(Ans == 1 & Corr == 0, 'MISS','what')))))
sig_st <- sig_raw_st %>% group_by(ID, Space, ISI) %>% count(dprime)
sig_st <- sig_st %>% spread(key = dprime, value = n)
sig_st[is.na(sig_st)] = 0
st_signal <- psycho::dprime(n_hit = sig_st$HIT, n_fa = sig_st$FA, n_miss = sig_st$MISS, 
                              n_cr = sig_st$CR, n_targets = sig_st$HIT+sig_st$MISS, 
                              n_distractors = sig_st$FA + sig_st$CR, adjusted = TRUE)
SIG_ST <- data.frame()
SIG_ST <- cbind(sig_st, st_signal)

ggbarplot(SIG_ST, x = "Space", y = "dprime", fill = "ISI", color = "black", size= 0.5, 
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, add = "mean_ci") + border(color = "black", size = 0.8) +
  scale_fill_aaas()

aov_data_st <- SIG_ST %>% convert_as_factor(Space, ISI) %>% select(ID, Space, ISI, dprime) %>% rename("sensitivity" = dprime)
aov_data_st$sensitivity <- as.numeric(as.character(aov_data_st$sensitivity))
aov_sig_ST <- aov(data = aov_data_st, sensitivity ~ Space*ISI)
summary(aov_sig_ST)

#=== R
acc_raw_R <- Rawdata %>% filter(Ans == 2) %>% group_by(ID, RC) %>% summarise(Corr = mean(Corr)) %>% 
  convert_as_factor(RC) %>% ungroup()
acc_raw_R$Type = factor(acc_raw_R$RC, levels=c(1,2,3), labels=c("ST+DL","DT+SL","DT+DL"))

ggbarplot(acc_raw_R, x = "Type", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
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
sig_STDS <- cbind(sig_R_stds, STDS_signal) %>% select("ID","dprime","beta") %>% rename("ST+DS" = dprime)
rm(sig_raw_R_stds)
#DTSS
sig_raw_R_dtss <- Rawdata %>% filter(Ans == 1 | RC == 2)
sig_raw_R_dtss <- sig_raw_R_dtss %>% select("ID", "Ans", "Corr")
sig_raw_R_dtss <- sig_raw_R_dtss %>% mutate(dprime = ifelse(Ans == 2 & Corr == 1, 'CR',
                                                            ifelse(Ans == 2 & Corr == 0, 'FA',
                                                                   ifelse(Ans == 1 & Corr == 1, 'HIT',
                                                                          ifelse(Ans == 1 & Corr == 0, 'MISS','what')))))
sig_R_dtss <- sig_raw_R_dtss %>% group_by(ID) %>% count(dprime)
sig_R_dtss <- sig_R_dtss %>% spread(key = dprime, value = n)
sig_R_dtss[is.na(sig_R_dtss)] = 0
DTSS_signal <- psycho::dprime(n_hit = sig_R_dtss$HIT, n_fa = sig_R_dtss$FA, n_miss = sig_R_dtss$MISS, 
                              n_cr = sig_R_dtss$CR, n_targets = sig_R_dtss$HIT + sig_R_dtss$MISS, 
                              n_distractors = sig_R_dtss$FA + sig_R_dtss$CR, adjusted = TRUE)
sig_DTSS <- data.frame()
sig_DTSS <- cbind(sig_R_dtss, DTSS_signal) %>% select("ID","dprime","beta") %>% rename("DT+SS" = dprime)
rm(sig_raw_R_dtss)
#DTDS
sig_raw_R_dtds <- Rawdata %>% filter(Ans == 1 | RC == 3)
sig_raw_R_dtds <- sig_raw_R_dtds %>% select("ID", "Ans", "Corr")
sig_raw_R_dtds <- sig_raw_R_dtds %>% mutate(dprime = ifelse(Ans == 2 & Corr == 1, 'CR',
                                                            ifelse(Ans == 2 & Corr == 0, 'FA',
                                                                   ifelse(Ans == 1 & Corr == 1, 'HIT',
                                                                          ifelse(Ans == 1 & Corr == 0, 'MISS','what')))))
sig_R_dtds <- sig_raw_R_dtds %>% group_by(ID) %>% count(dprime)
sig_R_dtds <- sig_R_dtds %>% spread(key = dprime, value = n)
sig_R_dtds[is.na(sig_R_dtds)] = 0
DTDS_signal <- psycho::dprime(n_hit = sig_R_dtds$HIT, n_fa = sig_R_dtds$FA, n_miss = sig_R_dtds$MISS, 
                              n_cr = sig_R_dtds$CR, n_targets = sig_R_dtds$HIT + sig_R_dtds$MISS, 
                              n_distractors = sig_R_dtds$FA + sig_R_dtds$CR, adjusted = TRUE)
sig_DTDS <- data.frame()
sig_DTDS <- cbind(sig_R_dtss, DTDS_signal) %>% select("ID","dprime","beta") %>% rename("DT+DS" = dprime)
rm(sig_raw_R_dtds)

sig_r <- cbind(sig_STDS,sig_DTSS, sig_DTDS)
sig_r <- sig_r %>% gather("ST+DS","DT+SS","DT+DS", key = "Type", value = "dprime")
sig_r <- sig_r %>% select("ID...1", "Type", "dprime","beta") %>% rename("ID" = ID...1)
rm(sig_STDS,sig_DTSS,sig_DTDS)


ggbarplot(sig_r, x = "Type", y = "dprime", fill = "Type", color = "black", size= 0.5, add = "mean_ci",
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 


#anova
aov_sig_R <- anova_test(data = sig_r, dv = dprime, wid = ID, within = Type)
get_anova_table(aov_sig_R)

sig_r_jasp <- sig_r %>% select("ID","Type","dprime")
sig_r_jasp <- sig_r_jasp %>% spread(key = Type, value = dprime)
write.csv(sig_r_jasp,"sig_r_jasp.csv")

#R(DTDS)
acc_raw_r_type <- Rawdata %>% filter(Ans == 2 & RC == 3)
acc_raw_r_type$Dist = factor(acc_raw_r_type$Type, levels = c(5,6,7,8), labels = c("Far","Far","Near","Near"))
acc_raw_r_type <- acc_raw_r_type %>% convert_as_factor(Dist)
acc_raw_r_type <- acc_raw_r_type %>% group_by(ID, Dist) %>% summarise(Corr = mean(Corr)) %>% ungroup()

ggbarplot(acc_raw_r_type, x = "Dist", y = "Corr", fill = "Dist", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 


# ST + R
acc_raw_STR <- Rawdata %>% filter(Ans == 2) %>% group_by(ID,SC, TC, RC) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_STR$Type = factor(acc_raw_STR$RC, levels=c(1,2,3), labels=c("ST+DS","DT+SS","DT+DS"))
acc_raw_STR <- acc_raw_STR %>% mutate(STC = ifelse(SC == 1 & TC == 1, 'Near Short',
                                                  ifelse(SC ==1 & TC == 2, 'Near Long',
                                                         ifelse(SC == 2 & TC == 1, 'Far Short',
                                                                ifelse(SC == 2 & TC == 2, "Far Long", "What"))))) 
acc_raw_STR <- acc_raw_STR %>% convert_as_factor(Type, STC)
ggbarplot(acc_raw_STR, x = "STC", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, 
          order = c("Near Short", "Near Long", "Far Short", "Far Long")) + border(color = "black", size = 0.8) +
  scale_fill_paired()

#anova
aov_raw_STR <- acc_raw_STR %>% select(ID, STC, Type, Corr)
aov_STR <- aov(Corr ~ Type*STC, data = aov_raw_STR)
summary(aov_STR)

jasp_STR <- aov_raw_STR %>% spread(key = Type, value = Corr)
jasp_STR_Farlong <- jasp_STR %>% filter(STC == "Far Long") %>% 
  rename("FL_ST+DS" = 'ST+DS', "FL_DT+SS" = 'DT+SS', "FL_DT+DS" = 'DT+DS') 
jasp_STR_Farshort <- jasp_STR %>% filter(STC == "Far Short") %>% 
  rename("FS_ST+DS" = 'ST+DS', "FS_DT+SS" = 'DT+SS', "FS_DT+DS" = 'DT+DS') 
jasp_STR_Nearlong <- jasp_STR %>% filter(STC == "Near Long") %>% 
  rename("NL_ST+DS" = 'ST+DS', "NL_DT+SS" = 'DT+SS', "NL_DT+DS" = 'DT+DS') 
jasp_STR_Nearshort <- jasp_STR %>% filter(STC == "Near Short") %>% 
  rename("NS_ST+DS" = 'ST+DS', "NS_DT+SS" = 'DT+SS', "NS_DT+DS" = 'DT+DS') 

jasp_ST_R <- merge(jasp_STR_Farlong,jasp_STR_Farshort, by = "ID")
jasp_ST_R <- merge(jasp_ST_R, jasp_STR_Nearlong, by ="ID")
jasp_ST_R <- merge(jasp_ST_R, jasp_STR_Nearshort, by ="ID")
write.csv(jasp_ST_R,"jasp_ST_R.csv")
write.csv(jasp_R,"jasp_R.csv")

#when near
acc_raw_TR_near <- Rawdata %>% filter(Ans == 2 & SC == 1) %>% group_by(ID,TC, RC) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_TR_near$Type = factor(acc_raw_TR_near$RC, levels=c(1,2,3), labels=c("ST+DS","DT+SS","DT+DS"))
acc_raw_TR_near <- acc_raw_TR_near %>% mutate(ISI = ifelse(TC == 1, 'Short',
                                                 ifelse(TC ==2, 'Long', "What"))) 
acc_raw_TR_near <- acc_raw_TR_near %>% convert_as_factor(Type, ISI)
ggbarplot(acc_raw_TR_near, x = "ISI", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, 
          order = c("Short", "Long")) + border(color = "black", size = 0.8) +
  scale_fill_nejm()

aov_raw_TR_near <- acc_raw_TR_near %>% select(ID, ISI, Type, Corr)
aov_TR_near <- aov(Corr ~ Type*ISI, data = aov_raw_TR_near)
summary(aov_TR_near)

##When near, STDS & DTSS
acc_raw_twor_near <- acc_raw_TR_near %>% filter(Type == "ST+DS" | Type == "DT+SS")
ggbarplot(acc_raw_twor_near, x = "ISI", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, 
          order = c("Short", "Long")) + border(color = "black", size = 0.8) +
  scale_fill_nejm()

aov_raw_twor_near <- acc_raw_twor_near %>% select(ID, ISI, Type, Corr)
aov_twor_near <- aov(Corr ~ Type*ISI, data = aov_raw_twor_near)
summary(aov_twor_near)


#when far
acc_raw_TR_far <- Rawdata %>% filter(Ans == 2 & SC == 2) %>% group_by(ID,TC, RC) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_TR_far$Type = factor(acc_raw_TR_far$RC, levels=c(1,2,3), labels=c("ST+DS","DT+SS","DT+DS"))
acc_raw_TR_far <- acc_raw_TR_far %>% mutate(ISI = ifelse(TC == 1, 'Short',
                                                           ifelse(TC ==2, 'Long', "What"))) 
acc_raw_TR_far <- acc_raw_TR_far %>% convert_as_factor(Type, ISI)
ggbarplot(acc_raw_TR_far, x = "ISI", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, 
          order = c("Short", "Long")) + border(color = "black", size = 0.8) +
  scale_fill_nejm()

aov_raw_TR_far <- acc_raw_TR_far %>% select(ID, ISI, Type, Corr)
aov_TR_far <- aov(Corr ~ Type*ISI, data = aov_raw_TR_far)
summary(aov_TR_far)

##When far, STDS & DTSS
acc_raw_twor_far <- acc_raw_TR_far %>% filter(Type == "ST+DS" | Type == "DT+SS")
ggbarplot(acc_raw_twor_far, x = "ISI", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, 
          order = c("Short", "Long")) + border(color = "black", size = 0.8) +
  scale_fill_nejm()

aov_raw_twor_far <- acc_raw_twor_far %>% select(ID, ISI, Type, Corr)
aov_twor_far <- aov(Corr ~ Type*ISI, data = aov_raw_twor_far)
summary(aov_twor_far)

# S + R
acc_raw_SR <- Rawdata %>% filter(Ans == 2) %>% group_by(ID,SC, RC) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_SR$Type = factor(acc_raw_SR$RC, levels=c(1,2,3), labels=c("ST+DS","DT+SS","DT+DS"))
acc_raw_SR <- acc_raw_SR %>% mutate(Space = ifelse(SC == 1, 'Near',
                                                   ifelse(SC ==2, 'Far', "What"))) 
acc_raw_SR <- acc_raw_SR %>% convert_as_factor(Type, Space)
ggbarplot(acc_raw_SR, x = "Space", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4, 0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, order = c("Near","Far")) + border(color = "black", size = 0.8) +
  scale_fill_nejm()

# T + R
acc_raw_TR <- Rawdata %>% filter(Ans == 2) %>% group_by(ID,TC, RC) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_TR$Type = factor(acc_raw_TR$RC, levels=c(1,2,3), labels=c("DS+ST","SS+DT","DS+DT"))
acc_raw_TR <- acc_raw_TR %>% mutate(ISI = ifelse(TC == 1, 'Short',
                                                   ifelse(TC ==2, 'Long', "What"))) 
acc_raw_TR <- acc_raw_TR %>% convert_as_factor(Type, ISI)
ggbarplot(acc_raw_TR, x = "ISI", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          order = c("Short", "Long"), palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) +
  scale_fill_aaas()

#Short ISI
acc_raw_SR_short <- Rawdata %>% filter(Ans == 2 & TC == 1) %>% group_by(ID,Space, RC) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_SR_short$Type = factor(acc_raw_SR_short$RC, levels=c(1,2,3), labels=c("ST+DS","DT+SS","DT+DS"))
acc_raw_SR_short <- acc_raw_SR_short %>% convert_as_factor(Type, Space)
ggbarplot(acc_raw_SR_short, x = "Space", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, 
          order = c("Near", "Far")) + border(color = "black", size = 0.8) +
  scale_fill_nejm()


aov_raw_SR_short <- acc_raw_SR_short %>% filter(Type != "DT+DS") %>% select(ID, Space, Type, Corr)
aov_raw_SR_short <- aov(Corr ~ Type*Space , data = aov_raw_SR_short)
summary(aov_raw_SR_short)


#Long ISI
acc_raw_SR_long <- Rawdata %>% filter(Ans == 2 & TC == 2) %>% group_by(ID,Space, RC) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_SR_long$Type = factor(acc_raw_SR_long$RC, levels=c(1,2,3), labels=c("ST+DS","DT+SS","DT+DS"))
acc_raw_SR_long <- acc_raw_SR_long %>% convert_as_factor(Type, Space)
ggbarplot(acc_raw_SR_long, x = "Space", y = "Corr", fill = "Type", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, 
          order = c("Near", "Far")) + border(color = "black", size = 0.8) +
  scale_fill_nejm()


aov_raw_SR_long <- acc_raw_SR_long %>% filter(Type != "DT+DS") %>% select(ID, Space, Type, Corr)
aov_raw_SR_long <- aov(Corr ~ Type*Space + Error(ID), data = aov_raw_SR_long)
summary(aov_raw_SR_long)

# order of presentation
acc_raw_order <- Rawdata %>% filter(Ans == 1  | RC == 1)
acc_raw_order$Order = factor(acc_raw_order$Type, levels = c(1,2,3,4,5,6,7,8), labels = c("First","First","Second","Second",
                                                                                         "First", "First","Second", "Second"))
acc_raw_O <- acc_raw_order %>% group_by(ID, Order) %>% summarise(Corr = mean(Corr)) %>% convert_as_factor(Order) %>% ungroup()
ggbarplot(acc_raw_O, x = "Order", y = "Corr", fill = "Order", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 

acc_raw_O2 <- acc_raw_O %>% spread(key = Order, value = Corr)
ggpaired(acc_raw_O2,cond1 = "First", cond2 = "Second", palette = "npg", color = "black", fill = "condition",
         line.color = "gray", add = "boxplot", ylab = "Correct Response") + border(color = "black", size = 0.8) +
  scale_fill_aaas()


acc_raw_O3 <- Rawdata %>% filter(Ans == 1)
acc_raw_O3$Order = factor(acc_raw_O3$Type, levels = c(1,2,3,4), labels = c("First","First","Second","Second"))
acc_raw_O3 <- acc_raw_O3 %>% group_by(ID, Order) %>% summarise(Corr = mean(Corr)) %>% convert_as_factor(Order) %>% ungroup()
ggbarplot(acc_raw_O3, x = "Order", y = "Corr", fill = "Order", color = "black", size= 0.5, add = "mean_ci",
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 

acc_raw_O4 <- acc_raw_O3 %>% spread(key = Order, value = Corr)
ggpaired(acc_raw_O4,cond1 = "First", cond2 = "Second", palette = "npg", color = "black", fill = "condition",
         line.color = "gray", add = "boxplot", ylab = "Correct Response") + border(color = "black", size = 0.8) 

# S + O
acc_raw_SO <- acc_raw_order %>% group_by(ID, Space, Order) %>% summarise(Corr = mean(Corr)) %>% 
  convert_as_factor(Space, Order) %>% ungroup()
ggbarplot(acc_raw_SO, x = "Space", y = "Corr", fill = "Order", color = "black", size= 0.5, add = "mean_ci",ylim = c(0.3,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 

# T + O
acc_raw_TO <- acc_raw_order %>% group_by(ID, ISI, Order) %>% summarise(Corr = mean(Corr)) %>% 
  convert_as_factor(ISI, Order) %>% ungroup()
ggbarplot(acc_raw_TO, x = "ISI", y = "Corr", fill = "Order", color = "black", size= 0.5, add = "mean_ci",
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 

# location of presentation
acc_raw_loc <- Rawdata %>% filter(Ans == 1 )
acc_raw_loc$Loc = factor(acc_raw_loc$Type, levels = c(1,2,3,4,5,6,7,8), labels = c("Left","Right","Left","Right",
                                                                                         "Left", "Left","Right", "Right"))
acc_raw_L <- acc_raw_loc %>% group_by(ID, Loc) %>% summarise(Corr = mean(Corr)) %>% convert_as_factor(Loc) %>% ungroup()
ggbarplot(acc_raw_L, x = "Loc", y = "Corr", fill = "Loc", color = "black", size= 0.5, add = "mean_ci", ylim = c(0.4,0.9),
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 

acc_raw_L2 <- acc_raw_L %>% spread(key = Loc, value = Corr)
ggpaired(acc_raw_L2,cond1 = "Left", cond2 = "Right", palette = "npg", color = "black", fill = "condition",
         line.color = "gray", add = "boxplot", ylab = "Correct Response") + border(color = "black", size = 0.8) +
  scale_fill_aaas()

    
# S + L
acc_raw_SL <- acc_raw_loc %>% group_by(ID, Space, Loc) %>% summarise(Corr = mean(Corr)) %>% 
  convert_as_factor(Space, Loc) %>% ungroup()
ggbarplot(acc_raw_SL, x = "Space", y = "Corr", fill = "Loc", color = "black", size= 0.5, add = "mean_ci",
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 

# T + L
acc_raw_TL <- acc_raw_loc %>% group_by(ID, ISI, Loc) %>% summarise(Corr = mean(Corr)) %>% 
  convert_as_factor(ISI, Loc) %>% ungroup()
ggbarplot(acc_raw_TL, x = "ISI", y = "Corr", fill = "Loc", color = "black", size= 0.5, add = "mean_ci",
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 

#share
acc_raw_share  <- Rawdata %>% filter(Ans == 2) 
acc_raw_share$share = factor(acc_raw_share$RC, levels=c(1,2,3), labels=c("share","share","no"))
acc_raw_share <- acc_raw_share %>% select(ID,share, Corr) %>% convert_as_factor(share)
acc_raw_share <- acc_raw_share %>% group_by(ID, share) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_share <- acc_raw_share %>% spread(key = share, value = Corr)
ggpaired(acc_raw_share, cond1 = "share", cond2 = "no", palette = "npg", color = "black", fill = "condition",
         line.color = "gray", add = "boxplot", ylab = "Correct Response") + border(color = "black", size = 0.8) 


#same different response
acc_raw_resp <- Rawdata %>% group_by(ID, Ans) %>% summarise(Corr = mean(Corr)) %>% ungroup()
acc_raw_resp$Resp = factor(acc_raw_resp$Ans, levels=c(1,2), labels=c("same","different"))
acc_raw_resp <- acc_raw_resp %>% convert_as_factor(Resp)
ggbarplot(acc_raw_resp, x = "Resp", y = "Corr", fill = "Resp", color = "black", size= 0.5, add = "mean_ci",
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) +
  scale_fill_nejm()

acc_raw_resp2 <- acc_raw_resp %>% select(ID, Resp, Corr) %>% spread(key = Resp, value = Corr)
ggpaired(acc_raw_resp2, cond1 = "same", cond2 = "different", palette = "npg", color = "black", fill = "condition",
         line.color = "gray", add = "boxplot", ylab = "Correct Response") + border(color = "black", size = 0.8) +
  scale_fill_nejm()



# ======RT=======
rawRT <- Rawdata %>% filter(RT > 0.2)
rawRT[,8] <- rawRT[,8]*1000


# R
rt_raw_R <- rawRT %>% filter(Ans == 2) %>% group_by(ID, RC) %>% summarise(RT = mean(RT)) %>% 
  convert_as_factor(RC) %>% ungroup()
rt_raw_R$Type = factor(rt_raw_R$RC, levels=c(1,2,3), labels=c('ST+DS','DT+SS','DT+DS'))

ggbarplot(rt_raw_R, x = "Type", y = "RT", fill = "Type", color = "black", size= 0.5, add = "mean_ci", 
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 

aov_rt_R <- anova_test(data = rt_raw_R, dv = RT, wid = ID, within = Type)
get_anova_table(aov_rt_R)

jasp_rt_r <- rt_raw_R %>% select(ID, Type, RT) %>% spread(key = Type, value = RT)
write.csv(jasp_rt_r, "RT_r.csv")

rt_stat.test <- rt_raw_R %>% pairwise_t_test(RT ~ Type, paired = TRUE, p.adjust.method = 
                                             "bonferroni")

# ST + R
rt_raw_STR <- rawRT %>% filter(Ans == 2) %>% group_by(ID,SC, TC, RC) %>% summarise(RT = mean(RT)) %>% ungroup()
rt_raw_STR$Type = factor(rt_raw_STR$RC, levels=c(1,2,3), labels=c('ST+DS','DT+SS','DT+DS'))
rt_raw_STR <- rt_raw_STR %>% mutate(STC = ifelse(SC == 1 & TC == 1, 'Near Short',
                                                   ifelse(SC ==1 & TC == 2, 'Near Long',
                                                          ifelse(SC == 2 & TC == 1, 'Far Short',
                                                                 ifelse(SC == 2 & TC == 2, "Far Long", "What"))))) 
rt_raw_STR <- rt_raw_STR %>% convert_as_factor(Type, STC)
ggbarplot(rt_raw_STR, x = "STC", y = "RT", fill = "Type", color = "black", size= 0.5, add = "mean_ci",
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8, order = c("Near Short", "Near Long",
                                                                                      "Far Short", "Far Long")) + border(color = "black", size = 0.8) 

#same different response
rt_raw_resp <- rawRT %>% group_by(ID, Ans) %>% summarise(RT = mean(RT)) %>% ungroup()
rt_raw_resp$Resp = factor(rt_raw_resp$Ans, levels=c(1,2), labels=c("same","different"))
rt_raw_resp <- rt_raw_resp %>% convert_as_factor(Resp)
ggbarplot(rt_raw_resp, x = "Resp", y = "RT", fill = "Resp", color = "black", size= 0.5, add = "mean_ci",
          palette = "npg", position = position_dodge(0.8), bar.width = 0.8) + border(color = "black", size = 0.8) 


#==signal detection=====
sgn_raw <- Rawdata 
sgn_raw <- sgn_raw %>% mutate(detect = ifelse(Ans == 1 & Corr ==1, 'hit',
                                             ifelse(Ans == 1 & Corr == 0, 'miss',
                                                    ifelse(Ans == 2 & Corr == 1, 'cr',
                                                           ifelse(Ans ==2 & Corr == 0, 'fa', 'what')))))
sgn_raw <- sgn_raw %>% group_by(ID, Space, ISI, detect) %>% count(detect) %>% ungroup()
sgn_raw <- sgn_raw %>% spread(key = detect, value = n)
sgn_indices <- psycho::dprime(sgn_raw$hit, sgn_raw$fa, sgn_raw$miss, sgn_raw$cr)
sgn_raw <- cbind(sgn_raw, sgn_indices)
rm(sgn_indices)
sgn_raw$Hitrate <- sgn_raw$hit/(sgn_raw$hit+sgn_raw$miss)
sgn_raw$Farate <- sgn_raw$fa/(sgn_raw$fa+sgn_raw$cr)

jasp_sgn <- sgn_raw %>% unite(STC, Space, ISI)
jasp_sgn <- jasp_sgn %>% select(ID, STC, dprime)
jasp_sgn <- jasp_sgn %>% spread(key = STC, value = dprime)
write.csv(jasp_sgn, "jasp_sgn.csv")

F1a <- ggbarplot(sgn_raw, x = "Space", y = "dprime", position = position_dodge(0.8),
          fill = "ISI", add = "mean_ci", ylim = c(0.5, 1.3), ylab = "Sensitivity") +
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
    legend.position = c(0.8, 0.9),
    legend.background = element_rect(color = "black"),
    legend.text = element_text(size = 12, family = "sans"),
    legend.margin = margin(t = 5, l =5, r= 5, b = 5),
    legend.key = element_rect(color = NA, fill = NA),
    legend.title.align = 0.5
  ) 
F1a

F2a <- Rawdata %>% filter(Ans == 2) %>% select(ID, Space, ISI, Type,Corr)
F2a <- F2a %>% group_by(ID, Space, ISI, Type) %>% summarise(Corr = mean(Corr))

F1b <- ggbarplot(F2a, x = "Space", y = "Corr", fill = "Type", color = "black",
                            order = c("Near", "Far"), size = 0.5, facet.by = "ISI",
                            ylim = c(0.6,0.9) ,position = position_dodge(0.8), 
                            bar.width = 0.8, add = "mean_ci") + xlab('Spatial distance') + ylab("Proportion correct") +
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
        legend.text = element_text(size = 12, family = "sans")
  )
F1b

F1_202409 <- ggarrange(F1a, F1b,labels = c("A","B"), ncol = 2, nrow = 1)
F1_202409

ggsave("F1_202409.png", width = 12, height = 5, dpi = 300)

## Figure
fg_st <- ggbarplot(acc_raw_ST, x = "Space", y = "Corr", fill = "ISI", color = "black",
                   order = c('Near','Far'), size = 0.5, ylim = c(0.5,0.9), position = position_dodge(0.8), 
                   bar.width = 0.8, add = "mean_ci", legend.title = "ISI",
                   palette = c("#F39B7FB2", "#8491B4B2"),) + xlab('Space Condition') + ylab('Proportion Correct')+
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
    legend.position = c(0.8, 0.8),
    legend.background = element_rect(color = "black"),
    legend.text = element_text(size = 12, family = "sans"),
    legend.margin = margin(t = 5, l =5, r= 5, b = 5),
    legend.key = element_rect(color = NA, fill = NA),
    legend.title.align = 0.5
  ) +labs(fill = NULL) + guides(fill=guide_legend(title = "ISI")) 
fg_st


stat.test <- acc_raw_R %>% pairwise_t_test(Corr ~ Type, paired = TRUE, p.adjust.method = 
                                             "bonferroni")

stat.test <- tibble::tribble(
  ~group1, ~group2, ~p.adj, ~p.signif,
  "ST+DL", "DT+SL", 1.000, "ns",
  "DT+SL", "DT+DL", 0.006, "**",
  "ST+DL", "DT+DL", 0.007, "**" )

stat.test <- stat.test %>%
  mutate(y.position = c(0.84,0.86,0.88))


fg_r <- ggbarplot(acc_raw_R, x = "Type", y = "Corr", fill = "#4DBBD5B2", color = "black",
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
fg_r 


stat.test2 <- sig_r %>% pairwise_t_test(dprime ~ Type, paired = TRUE, p.adjust.method = 
                                             "bonferroni")

stat.test2 <- tibble::tribble(
  ~group1, ~group2, ~p.adj, ~p.signif,
  "ST+DL", "DT+SL", 1, "ns",
  "DT+SL", "DT+DL", 0.004, "**",
  "ST+DL", "DT+DL", 0.010, "*" )

stat.test2 <- stat.test2 %>%
  mutate(y.position = c(1.17,1.27,1.35))

sig_r$Type = factor(sig_r$Type, levels=c("ST+DS","DT+SS","DT+DS"), labels=c("ST+DL","DT+SL","DT+DL"))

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
  ) 

fg_sig

fg_exp1b <- ggbarplot(acc_raw_STR, x = "STC", y = "Corr", fill = "Type", color = "black",
                      order = c("Near Short", "Near Long", "Far Short", "Far Long"), size = 0.5, 
                      ylim = c(0.5,0.9) ,position = position_dodge(0.8), 
                    bar.width = 0.8, add = "mean_ci") + xlab('Spatial distance(near/far) ISI(short/long)') + ylab("Proportion correct") +
  theme(plot.margin = unit(c(1.5, 1, 1, 1), "cm"),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.title = element_text(size = 14, color = "black", face = "bold", family = "sans"),
    axis.text = element_text(size = 9, color = "black", family = "sans"),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.ticks.x = element_blank()
  )
fg_exp1b
ggsave("fg_exp1b.png", width = 12, height = 5, dpi = 300)

levels(Rawdata$ISI) <- c("short ISI", "long ISI")


fg_ex1c <- ggbarplot(Rawdata, x = "Type2", y = "Corr", fill = "Type2", color = "black",
          order = c("Near", "Far"), size = 0.5, facet.by = "ISI",
          ylim = c(0.5,0.9) ,position = position_dodge(0.8), 
          bar.width = 0.8, add = "mean_ci") + xlab('Spatial distance') + ylab("Proportion correct") +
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
  )
fg_ex1c


fg_exp1_0819_same <- Rawdata %>% filter(Ans == 1)
fg_exp1_0819_same <- fg_exp1_0819_same %>% group_by(ID, Space, ISI, Type2) %>% summarise(Corr = mean(Corr)) 

fg_exp1_0819_d <- Rawdata %>% filter(Ans == 2)
fg_exp1_0819_d <- fg_exp1_0819_d %>% group_by(ID, Space, ISI, Type2) %>%  summarise(Corr = mean(Corr)) 

fg_exp1_0819 <- rbind(fg_exp1_0819_same,fg_exp1_0819_d) %>% rename("Type" = Type2)

fg_exp1_0819$Type <- factor(fg_exp1_0819$Type, levels = c("Same", "ST+DL","DT+SL","DT+DL"))
fg_ex1d <- ggbarplot(fg_exp1_0819, x = "Space", y = "Corr", fill = "Type", color = "black",
                     order = c("Near", "Far"), size = 0.5, facet.by = "ISI",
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
fg_ex1d

ggsave("fg_exp1d.png", width = 7, height = 5, dpi = 300)

Rawdata2 <- Rawdata
levels(Rawdata$Space) <- c("short spatial distance", "long spatial distance")
fg_ex1d <- ggbarplot(Rawdata, x = "ISI", y = "Corr", fill = "Type", color = "black",
                     order = c("Short", "Long"), size = 0.5, facet.by = "Space",
                     ylim = c(0.5,0.9) ,position = position_dodge(0.8), 
                     bar.width = 0.8, add = "mean_ci") + xlab('ISI') + ylab("Proportion correct") +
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
  )
fg_ex1d
ggsave("fg_ex1d.png", width = 7, height = 5, dpi = 300)


fg_exp1 <- ggarrange(fg_st, fg_exp1b,labels = c("A","B"), ncol = 2, nrow = 1)
fg_exp1
ggsave("fg_exp1.png", width = 12, height = 5, dpi = 300)
